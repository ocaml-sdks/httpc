#!/bin/sh
# ocaml-tls against OpenSSL in httpc's client, with lighttpd (and its
# OpenSSL) as the server:
#   bench/run.sh DIR [PORT]
# DIR receives the certificates, the files served (64 MiB) and lighttpd's
# configuration. The server allows TLS 1.3 with AES-128-GCM and X25519
# only, so that both clients use the same. It needs lighttpd with mod_openssl and mod_h2, and the
# openssl command. With BENCH_READ=next_slice in the environment, the
# client reads bodies with Body.next_slice rather than Body.next.
set -e
dir=$(realpath "$1")
port=${2:-8443}
mkdir -p "$dir/www"
cd "$dir"
if [ ! -f ca.pem ]; then
  # A CA, and a P-256 certificate for 127.0.0.1 that it signs.
  openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-256 -nodes \
    -keyout ca.key -out ca.pem -days 2 -subj /CN=bench-ca 2>/dev/null
  openssl req -newkey ec -pkeyopt ec_paramgen_curve:P-256 -nodes \
    -keyout server.key -out server.csr -subj /CN=127.0.0.1 2>/dev/null
  printf 'subjectAltName=IP:127.0.0.1\n' > ext.cnf
  openssl x509 -req -in server.csr -CA ca.pem -CAkey ca.key \
    -CAcreateserial -out server.pem -days 2 -extfile ext.cnf 2>/dev/null
  head -c 67108864 /dev/urandom > www/big
  head -c 1024 /dev/urandom > www/small
fi
cat > lighttpd.conf <<CONF
server.document-root = "$dir/www"
server.bind = "127.0.0.1"
server.port = $port
server.modules += ("mod_openssl")
ssl.engine = "enable"
ssl.pemfile = "$dir/server.pem"
ssl.privkey = "$dir/server.key"
server.max-keep-alive-requests = 65535
# Over HTTP/2, httpc's GET ends its stream with an empty DATA frame, not
# with its HEADERS, which lighttpd 1.4.85 takes for a body and refuses.
server.http-parseopts = ("method-get-body" => "enable")
# The same for both clients: TLS 1.3, AES-128-GCM, X25519.
ssl.openssl.ssl-conf-cmd = ("MinProtocol" => "TLSv1.3",
  "Ciphersuites" => "TLS_AES_128_GCM_SHA256", "Groups" => "X25519")
server.errorlog = "$dir/error.log"
mimetype.assign = ("" => "application/octet-stream")
CONF
lighttpd -D -f lighttpd.conf &
server=$!
trap 'kill $server' EXIT
sleep 1
cd - >/dev/null
dune exec --no-print-directory bench/bench_tls.exe -- "$dir/ca.pem" \
  "https://127.0.0.1:$port"
