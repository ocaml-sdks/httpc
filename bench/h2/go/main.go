// The Go side of bench/run_h2.sh, with the standard library only:
//
//	gobench server -port P -dir DIR
//	    Serves on 127.0.0.1:P in clear (HTTP/1.1, and HTTP/2 with prior
//	    knowledge) and on 127.0.0.1:P+1 with TLS (ALPN h2 and http/1.1),
//	    with a certificate for 127.0.0.1 signed by a CA written to
//	    DIR/ca.pem. POST /echo sends the request's body back; GET
//	    /download?size=N sends N bytes.
//	gobench client -url URL -n N -duration D [-download SIZE] [-proto h2c|h1|h2]
//	    N requests at once over one connection (HTTP/2), or N connections
//	    (HTTP/1.1), for D seconds after a warm-up; prints one line of
//	    key=value, as bench_h2.exe does. A reference for httpc's figures.
package main

import (
	"bytes"
	"context"
	"crypto/ecdsa"
	"crypto/elliptic"
	"crypto/rand"
	"crypto/tls"
	"crypto/x509"
	"crypto/x509/pkix"
	"encoding/pem"
	"flag"
	"fmt"
	"io"
	"log"
	"math/big"
	"net"
	"net/http"
	"os"
	"path/filepath"
	"runtime"
	"sort"
	"strconv"
	"sync"
	"sync/atomic"
	"syscall"
	"time"
)

func main() {
	if len(os.Args) < 2 {
		log.Fatal("usage: gobench server|client ...")
	}
	switch os.Args[1] {
	case "server":
		server(os.Args[2:])
	case "client":
		client(os.Args[2:])
	default:
		log.Fatal("usage: gobench server|client ...")
	}
}

// A CA, and a P-256 certificate for 127.0.0.1 that it signs.
func certificates(dir string) tls.Certificate {
	caKey, err := ecdsa.GenerateKey(elliptic.P256(), rand.Reader)
	check(err)
	now := time.Now()
	ca := &x509.Certificate{
		SerialNumber:          big.NewInt(1),
		Subject:               pkix.Name{CommonName: "bench-ca"},
		NotBefore:             now.Add(-time.Hour),
		NotAfter:              now.Add(48 * time.Hour),
		IsCA:                  true,
		BasicConstraintsValid: true,
		KeyUsage:              x509.KeyUsageCertSign | x509.KeyUsageDigitalSignature,
	}
	caDER, err := x509.CreateCertificate(rand.Reader, ca, ca, &caKey.PublicKey, caKey)
	check(err)
	caCert, err := x509.ParseCertificate(caDER)
	check(err)
	key, err := ecdsa.GenerateKey(elliptic.P256(), rand.Reader)
	check(err)
	leaf := &x509.Certificate{
		SerialNumber: big.NewInt(2),
		Subject:      pkix.Name{CommonName: "127.0.0.1"},
		NotBefore:    now.Add(-time.Hour),
		NotAfter:     now.Add(48 * time.Hour),
		KeyUsage:     x509.KeyUsageDigitalSignature,
		ExtKeyUsage:  []x509.ExtKeyUsage{x509.ExtKeyUsageServerAuth},
		IPAddresses:  []net.IP{net.ParseIP("127.0.0.1")},
	}
	leafDER, err := x509.CreateCertificate(rand.Reader, leaf, caCert, &key.PublicKey, caKey)
	check(err)
	pemCA := pem.EncodeToMemory(&pem.Block{Type: "CERTIFICATE", Bytes: caDER})
	check(os.WriteFile(filepath.Join(dir, "ca.pem"), pemCA, 0o644))
	return tls.Certificate{Certificate: [][]byte{leafDER, caDER}, PrivateKey: key}
}

func server(args []string) {
	fs := flag.NewFlagSet("server", flag.ExitOnError)
	port := fs.Int("port", 8480, "port in clear; TLS on the next one")
	dir := fs.String("dir", ".", "where ca.pem goes")
	fs.Parse(args)
	blob := bytes.Repeat([]byte("0123456789abcdef"), 1<<16) // 1 MiB
	mux := http.NewServeMux()
	mux.HandleFunc("POST /echo", func(w http.ResponseWriter, r *http.Request) {
		body, err := io.ReadAll(r.Body)
		if err != nil {
			http.Error(w, err.Error(), 400)
			return
		}
		w.Header().Set("Content-Type", "application/octet-stream")
		w.Header().Set("Content-Length", strconv.Itoa(len(body)))
		w.Write(body)
	})
	mux.HandleFunc("GET /download", func(w http.ResponseWriter, r *http.Request) {
		size, err := strconv.Atoi(r.URL.Query().Get("size"))
		if err != nil || size < 0 {
			http.Error(w, "size", 400)
			return
		}
		w.Header().Set("Content-Type", "application/octet-stream")
		w.Header().Set("Content-Length", strconv.Itoa(size))
		for size > 0 {
			n := min(size, len(blob))
			w.Write(blob[:n])
			size -= n
		}
	})
	h2 := &http.HTTP2Config{MaxConcurrentStreams: 4096}
	var clear http.Protocols
	clear.SetHTTP1(true)
	clear.SetUnencryptedHTTP2(true)
	plain := &http.Server{
		Addr: fmt.Sprintf("127.0.0.1:%d", *port), Handler: mux,
		Protocols: &clear, HTTP2: h2,
	}
	var secure http.Protocols
	secure.SetHTTP1(true)
	secure.SetHTTP2(true)
	cert := certificates(*dir)
	tlsServer := &http.Server{
		Addr: fmt.Sprintf("127.0.0.1:%d", *port+1), Handler: mux,
		Protocols: &secure, HTTP2: h2,
		TLSConfig: &tls.Config{Certificates: []tls.Certificate{cert}},
	}
	go func() { log.Fatal(tlsServer.ListenAndServeTLS("", "")) }()
	log.Fatal(plain.ListenAndServe())
}

func cpuSeconds() (float64, float64) {
	var ru syscall.Rusage
	check(syscall.Getrusage(syscall.RUSAGE_SELF, &ru))
	tv := func(t syscall.Timeval) float64 { return float64(t.Sec) + float64(t.Usec)/1e6 }
	return tv(ru.Utime), tv(ru.Stime)
}

func client(args []string) {
	fs := flag.NewFlagSet("client", flag.ExitOnError)
	url := fs.String("url", "", "base URL: http://127.0.0.1:P or https://127.0.0.1:P+1")
	n := fs.Int("n", 1, "requests at once")
	// connections= counts the dials of the whole run: at N = 1000, Go's
	// transport dials for many of the first requests at once, before the
	// first connection is up. new_connections= counts those of the
	// measure.
	duration := fs.Float64("duration", 3, "seconds measured")
	warmup := fs.Float64("warmup", 0.5, "seconds before")
	download := fs.Int("download", 0, "GET /download of this size, rather than POST /echo")
	size := fs.Int("size", 100, "the echo's body")
	proto := fs.String("proto", "h2c", "h2c, h1 (one connection per request at once), or h2 (TLS)")
	ca := fs.String("ca", "", "the CA's PEM, for TLS")
	fs.Parse(args)
	var dials atomic.Int64
	dialer := &net.Dialer{}
	tr := &http.Transport{
		MaxIdleConnsPerHost: *n, DisableCompression: true,
		DialContext: func(ctx context.Context, network, addr string) (net.Conn, error) {
			dials.Add(1)
			return dialer.DialContext(ctx, network, addr)
		},
	}
	var p http.Protocols
	switch *proto {
	case "h2c":
		p.SetUnencryptedHTTP2(true)
	case "h1":
		p.SetHTTP1(true)
	case "h2":
		p.SetHTTP2(true)
		pool := x509.NewCertPool()
		pemCA, err := os.ReadFile(*ca)
		check(err)
		pool.AppendCertsFromPEM(pemCA)
		tr.TLSClientConfig = &tls.Config{RootCAs: pool}
	default:
		log.Fatal("proto")
	}
	tr.Protocols = &p
	tr.HTTP2 = &http.HTTP2Config{StrictMaxConcurrentRequests: true}
	c := &http.Client{Transport: tr}
	payload := bytes.Repeat([]byte("x"), *size)
	one := func() error {
		var resp *http.Response
		var err error
		if *download > 0 {
			resp, err = c.Get(fmt.Sprintf("%s/download?size=%d", *url, *download))
		} else {
			resp, err = c.Post(*url+"/echo", "application/octet-stream", bytes.NewReader(payload))
		}
		if err != nil {
			return err
		}
		got, err := io.Copy(io.Discard, resp.Body)
		resp.Body.Close()
		if err != nil {
			return err
		}
		want := int64(*size)
		if *download > 0 {
			want = int64(*download)
		}
		if resp.StatusCode != 200 || got != want {
			return fmt.Errorf("status %d, %d bytes", resp.StatusCode, got)
		}
		return nil
	}
	// Workers run until the deadline; those of the measure record their
	// latencies.
	run := func(seconds float64, record bool) ([][]time.Duration, int64) {
		deadline := time.Now().Add(time.Duration(seconds * float64(time.Second)))
		lat := make([][]time.Duration, *n)
		var errors atomic.Int64
		var wg sync.WaitGroup
		for i := 0; i < *n; i++ {
			wg.Add(1)
			go func(i int) {
				defer wg.Done()
				for time.Now().Before(deadline) {
					t0 := time.Now()
					if err := one(); err != nil {
						if errors.Add(1) == 1 {
							log.Print(err)
						}
						continue
					}
					if record {
						lat[i] = append(lat[i], time.Since(t0))
					}
				}
			}(i)
		}
		wg.Wait()
		return lat, errors.Load()
	}
	warm, _ := run(*warmup, true)
	warmReqs := 0
	for _, l := range warm {
		warmReqs += len(l)
	}
	dials0 := dials.Load()
	var ms0 runtime.MemStats
	runtime.ReadMemStats(&ms0)
	usr0, sys0 := cpuSeconds()
	t0 := time.Now()
	lat, errors := run(*duration, true)
	wall := time.Since(t0).Seconds()
	usr1, sys1 := cpuSeconds()
	usr, sys := usr1-usr0, sys1-sys0
	cpu := usr + sys
	var ms1 runtime.MemStats
	runtime.ReadMemStats(&ms1)
	var all []time.Duration
	for _, l := range lat {
		all = append(all, l...)
	}
	sort.Slice(all, func(i, j int) bool { return all[i] < all[j] })
	reqs := len(all)
	pct := func(p float64) float64 {
		if reqs == 0 {
			return 0
		}
		return float64(all[min(reqs-1, int(p*float64(reqs)))].Microseconds())
	}
	fmt.Printf("reqs=%d all_reqs=%d errors=%d wall_s=%.3f rps=%.0f p50_us=%.0f p99_us=%.0f usr_s=%.3f sys_s=%.3f cpu_us_req=%.1f alloc_B_req=%.0f gcs=%d gomaxprocs=%d connections=%d new_connections=%d\n",
		reqs, reqs+warmReqs, errors, wall, float64(reqs)/wall, pct(0.5), pct(0.99), usr, sys,
		cpu/float64(max(reqs, 1))*1e6,
		float64(ms1.TotalAlloc-ms0.TotalAlloc)/float64(max(reqs, 1)),
		ms1.NumGC-ms0.NumGC, runtime.GOMAXPROCS(0), dials.Load(), dials.Load()-dials0)
}

func check(err error) {
	if err != nil {
		log.Fatal(err)
	}
}
