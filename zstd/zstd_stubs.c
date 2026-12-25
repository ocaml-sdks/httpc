#define CAML_NAME_SPACE
#include <caml/alloc.h>
#include <caml/bigarray.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#include <stdlib.h>
#include <string.h>
#include <zstd.h>

/* ZSTD_d_windowLogMax, which bounds the memory that a frame makes a decoder
   take, came with 1.4.0: before, libzstd allows a window of 128 MiB for
   each stream, and window_log_max would do nothing. */
#if ZSTD_VERSION_NUMBER < 10400
#error "navette-zstd needs libzstd 1.4.0 or later"
#endif

/* RFC 9659: an encoder for Content-Encoding: zstd uses a window of 8 MiB
   (2^23) at most, and decoders, ours by default, refuse more. libzstd's
   levels up to 19 keep to it; 20 to 22 take 32 to 128 MiB. */
static size_t limit_window(ZSTD_CCtx *c, int level) {
  if (level > 19)
    return ZSTD_CCtx_setParameter(c, ZSTD_c_windowLog, 23);
  return 0;
}

/* Custom block wrappers for ZSTD_DStream and ZSTD_CStream. */

#define DStream_val(v) (*((ZSTD_DStream **)Data_custom_val(v)))
#define CStream_val(v) (*((ZSTD_CStream **)Data_custom_val(v)))
#define TmpBuf_val(v) (*((void **)Data_custom_val(v)))

static void finalize_tmpbuf(value v) {
  void *p = TmpBuf_val(v);
  if (p != NULL) {
    free(p);
    TmpBuf_val(v) = NULL;
  }
}

static struct custom_operations tmpbuf_ops = {
    "navette.zstd.tmpbuf",
    finalize_tmpbuf,
    custom_compare_default,
    custom_hash_default,
    custom_serialize_default,
    custom_deserialize_default,
    custom_compare_ext_default,
    custom_fixed_length_default,
};

static void finalize_dstream(value v) {
  ZSTD_DStream *d = DStream_val(v);
  if (d != NULL) {
    ZSTD_freeDStream(d);
    DStream_val(v) = NULL;
  }
}

static struct custom_operations dstream_ops = {
    "navette.zstd.dstream",
    finalize_dstream,
    custom_compare_default,
    custom_hash_default,
    custom_serialize_default,
    custom_deserialize_default,
    custom_compare_ext_default,
    custom_fixed_length_default,
};

static void finalize_cstream(value v) {
  ZSTD_CStream *c = CStream_val(v);
  if (c != NULL) {
    ZSTD_freeCStream(c);
    CStream_val(v) = NULL;
  }
}

static struct custom_operations cstream_ops = {
    "navette.zstd.cstream",
    finalize_cstream,
    custom_compare_default,
    custom_hash_default,
    custom_serialize_default,
    custom_deserialize_default,
    custom_compare_ext_default,
    custom_fixed_length_default,
};

static value alloc_ok(value x) {
  CAMLparam1(x);
  CAMLlocal1(res);
  res = caml_alloc_small(1, 0);
  Field(res, 0) = x;
  CAMLreturn(res);
}

static value alloc_error(const char *msg) {
  CAMLparam0();
  CAMLlocal2(s, res);
  s = caml_copy_string(msg);
  res = caml_alloc_small(1, 1);
  Field(res, 0) = s;
  CAMLreturn(res);
}

CAMLprim value navette_zstd_version_number(value v_unit) {
  (void)v_unit;
  return Val_int((int)ZSTD_versionNumber());
}

CAMLprim value navette_zstd_min_level(value v_unit) {
  (void)v_unit;
  return Val_int(ZSTD_minCLevel());
}

CAMLprim value navette_zstd_max_level(value v_unit) {
  (void)v_unit;
  return Val_int(ZSTD_maxCLevel());
}

CAMLprim value navette_zstd_window_log_bounds(value v_unit) {
  CAMLparam1(v_unit);
  CAMLlocal1(res);
  ZSTD_bounds b = ZSTD_dParam_getBounds(ZSTD_d_windowLogMax);
  int lo = ZSTD_isError(b.error) ? 10 : b.lowerBound;
  int hi = ZSTD_isError(b.error) ? 30 : b.upperBound;
  res = caml_alloc_small(2, 0);
  Field(res, 0) = Val_int(lo);
  Field(res, 1) = Val_int(hi);
  CAMLreturn(res);
}

CAMLprim value navette_zstd_dstream_create(value v_window_log_max) {
  CAMLparam1(v_window_log_max);
  CAMLlocal1(v);
  int wlog = Int_val(v_window_log_max);
  /* Allocate custom block first so GC finaliser cleans up if anything raises.
     What a decoder holds before its first frame: most frames have small
     windows, and declaring the largest would make each response decoded
     push the major GC. The decoder frees its memory at the end of the
     stream or on an error; the finaliser is for decoders dropped before. */
  v = caml_alloc_custom_mem(&dstream_ops, sizeof(ZSTD_DStream *), 131072);
  DStream_val(v) = NULL;
  ZSTD_DStream *d = ZSTD_createDStream();
  if (d == NULL) {
    caml_raise_out_of_memory();
  }
  DStream_val(v) = d;
  size_t r = ZSTD_initDStream(d);
  if (ZSTD_isError(r)) {
    const char *msg = ZSTD_getErrorName(r);
    ZSTD_freeDStream(d);
    DStream_val(v) = NULL;
    caml_failwith(msg);
  }
  if (wlog > 0) {
    r = ZSTD_DCtx_setParameter(d, ZSTD_d_windowLogMax, wlog);
    if (ZSTD_isError(r)) {
      const char *msg = ZSTD_getErrorName(r);
      ZSTD_freeDStream(d);
      DStream_val(v) = NULL;
      caml_invalid_argument(msg);
    }
  }
  CAMLreturn(v);
}

CAMLprim value navette_zstd_dstream_close(value v_d) {
  ZSTD_DStream *d = DStream_val(v_d);
  if (d != NULL) {
    ZSTD_freeDStream(d);
    DStream_val(v_d) = NULL;
  }
  return Val_unit;
}

/* (dstream, in_ba, in_off, in_len, out_ba) ->
   (int * int * bool, string) result  =  Ok (consumed, produced, frame_done) */
CAMLprim value navette_zstd_dstream_decompress(value v_d, value v_in,
                                               value v_in_off, value v_in_len,
                                               value v_out) {
  CAMLparam5(v_d, v_in, v_in_off, v_in_len, v_out);
  CAMLlocal1(tup);

  ZSTD_DStream *d = DStream_val(v_d);
  if (d == NULL) {
    caml_invalid_argument("Navette_zstd: decoder is closed");
  }
  intnat in_off = Long_val(v_in_off);
  intnat in_len = Long_val(v_in_len);
  intnat in_dim = Caml_ba_array_val(v_in)->dim[0];
  intnat out_dim = Caml_ba_array_val(v_out)->dim[0];
  if (in_off < 0 || in_len < 0 || in_off > in_dim ||
      in_len > in_dim - in_off) {
    caml_invalid_argument("Navette_zstd: input slice out of bounds");
  }

  ZSTD_inBuffer zin;
  zin.src = (const char *)Caml_ba_data_val(v_in) + in_off;
  zin.size = (size_t)in_len;
  zin.pos = 0;

  ZSTD_outBuffer zout;
  zout.dst = Caml_ba_data_val(v_out);
  zout.size = (size_t)out_dim;
  zout.pos = 0;

  size_t ret = ZSTD_decompressStream(d, &zout, &zin);
  if (ZSTD_isError(ret)) {
    CAMLreturn(alloc_error(ZSTD_getErrorName(ret)));
  }

  tup = caml_alloc_small(3, 0);
  Field(tup, 0) = Val_long((intnat)zin.pos);
  Field(tup, 1) = Val_long((intnat)zout.pos);
  Field(tup, 2) = Val_bool(ret == 0);
  CAMLreturn(alloc_ok(tup));
}

/* The content size that a frame's header declares, from the frame's first
   bytes (at most ZSTD_FRAMEHEADERSIZE_MAX of them): -1 when the header does
   not declare a size; -2 when the header is invalid or the declared size
   exceeds OCaml's [max_int]; 0 for a skippable frame. */
CAMLprim value navette_zstd_frame_content_size(value v_s) {
  CAMLparam1(v_s);
  unsigned long long n =
      ZSTD_getFrameContentSize(String_val(v_s), caml_string_length(v_s));
  if (n == ZSTD_CONTENTSIZE_UNKNOWN)
    CAMLreturn(Val_long(-1));
  if (n == ZSTD_CONTENTSIZE_ERROR || n > (unsigned long long)Max_long)
    CAMLreturn(Val_long(-2));
  CAMLreturn(Val_long((intnat)n));
}

CAMLprim value navette_zstd_cstream_create(value v_level) {
  CAMLparam1(v_level);
  CAMLlocal1(v);
  int level = Int_val(v_level);
  v = caml_alloc_custom_mem(&cstream_ops, sizeof(ZSTD_CStream *), 131072);
  CStream_val(v) = NULL;
  ZSTD_CStream *c = ZSTD_createCStream();
  if (c == NULL) {
    caml_raise_out_of_memory();
  }
  CStream_val(v) = c;
  size_t r = ZSTD_initCStream(c, level);
  if (!ZSTD_isError(r))
    r = limit_window(c, level);
  if (ZSTD_isError(r)) {
    const char *msg = ZSTD_getErrorName(r);
    ZSTD_freeCStream(c);
    CStream_val(v) = NULL;
    caml_invalid_argument(msg);
  }
  CAMLreturn(v);
}

CAMLprim value navette_zstd_cstream_close(value v_c) {
  ZSTD_CStream *c = CStream_val(v_c);
  if (c != NULL) {
    ZSTD_freeCStream(c);
    CStream_val(v_c) = NULL;
  }
  return Val_unit;
}

/* (cstream, in_str, in_off, in_len, out_ba) ->
   (int * int, string) result = Ok (consumed, produced) */
CAMLprim value navette_zstd_cstream_compress(value v_c, value v_in,
                                             value v_in_off, value v_in_len,
                                             value v_out) {
  CAMLparam5(v_c, v_in, v_in_off, v_in_len, v_out);
  CAMLlocal1(tup);

  ZSTD_CStream *c = CStream_val(v_c);
  if (c == NULL) {
    caml_invalid_argument("Navette_zstd: encoder is closed");
  }
  intnat in_off = Long_val(v_in_off);
  intnat in_len = Long_val(v_in_len);
  intnat in_dim = (intnat)caml_string_length(v_in);
  intnat out_dim = Caml_ba_array_val(v_out)->dim[0];
  if (in_off < 0 || in_len < 0 || in_off > in_dim ||
      in_len > in_dim - in_off) {
    caml_invalid_argument("Navette_zstd: input slice out of bounds");
  }

  ZSTD_inBuffer zin;
  zin.src = String_val(v_in) + in_off;
  zin.size = (size_t)in_len;
  zin.pos = 0;

  ZSTD_outBuffer zout;
  zout.dst = Caml_ba_data_val(v_out);
  zout.size = (size_t)out_dim;
  zout.pos = 0;

  size_t ret = ZSTD_compressStream(c, &zout, &zin);
  if (ZSTD_isError(ret)) {
    CAMLreturn(alloc_error(ZSTD_getErrorName(ret)));
  }

  tup = caml_alloc_small(2, 0);
  Field(tup, 0) = Val_long((intnat)zin.pos);
  Field(tup, 1) = Val_long((intnat)zout.pos);
  CAMLreturn(alloc_ok(tup));
}

/* (cstream, out_ba) -> (int * bool, string) result = Ok (produced, done) */
CAMLprim value navette_zstd_cstream_flush(value v_c, value v_out) {
  CAMLparam2(v_c, v_out);
  CAMLlocal1(tup);

  ZSTD_CStream *c = CStream_val(v_c);
  if (c == NULL) {
    caml_invalid_argument("Navette_zstd: encoder is closed");
  }
  intnat out_dim = Caml_ba_array_val(v_out)->dim[0];
  ZSTD_outBuffer zout;
  zout.dst = Caml_ba_data_val(v_out);
  zout.size = (size_t)out_dim;
  zout.pos = 0;

  size_t ret = ZSTD_flushStream(c, &zout);
  if (ZSTD_isError(ret)) {
    CAMLreturn(alloc_error(ZSTD_getErrorName(ret)));
  }

  tup = caml_alloc_small(2, 0);
  Field(tup, 0) = Val_long((intnat)zout.pos);
  Field(tup, 1) = Val_bool(ret == 0);
  CAMLreturn(alloc_ok(tup));
}

/* (cstream, out_ba) -> (int * bool, string) result = Ok (produced, done) */
CAMLprim value navette_zstd_cstream_end(value v_c, value v_out) {
  CAMLparam2(v_c, v_out);
  CAMLlocal1(tup);

  ZSTD_CStream *c = CStream_val(v_c);
  if (c == NULL) {
    caml_invalid_argument("Navette_zstd: encoder is closed");
  }
  intnat out_dim = Caml_ba_array_val(v_out)->dim[0];
  ZSTD_outBuffer zout;
  zout.dst = Caml_ba_data_val(v_out);
  zout.size = (size_t)out_dim;
  zout.pos = 0;

  size_t ret = ZSTD_endStream(c, &zout);
  if (ZSTD_isError(ret)) {
    CAMLreturn(alloc_error(ZSTD_getErrorName(ret)));
  }

  tup = caml_alloc_small(2, 0);
  Field(tup, 0) = Val_long((intnat)zout.pos);
  Field(tup, 1) = Val_bool(ret == 0);
  CAMLreturn(alloc_ok(tup));
}

CAMLprim value navette_zstd_compress_string(value v_level, value v_src) {
  CAMLparam2(v_level, v_src);
  CAMLlocal2(v_tmp, res);

  int level = Int_val(v_level);
  size_t src_len = caml_string_length(v_src);
  size_t bound = ZSTD_compressBound(src_len);
  if (ZSTD_isError(bound)) {
    caml_failwith(ZSTD_getErrorName(bound));
  }
  v_tmp = caml_alloc_custom(&tmpbuf_ops, sizeof(void *), 0, 1);
  TmpBuf_val(v_tmp) = NULL;
  ZSTD_CCtx *c = ZSTD_createCCtx();
  if (c == NULL) {
    caml_raise_out_of_memory();
  }
  void *tmp = malloc(bound > 0 ? bound : 1);
  if (tmp == NULL) {
    ZSTD_freeCCtx(c);
    caml_raise_out_of_memory();
  }
  TmpBuf_val(v_tmp) = tmp;
  size_t r = ZSTD_CCtx_setParameter(c, ZSTD_c_compressionLevel, level);
  if (!ZSTD_isError(r))
    r = limit_window(c, level);
  if (!ZSTD_isError(r))
    r = ZSTD_compress2(c, tmp, bound, String_val(v_src), src_len);
  ZSTD_freeCCtx(c);
  if (ZSTD_isError(r)) {
    const char *msg = ZSTD_getErrorName(r);
    free(tmp);
    TmpBuf_val(v_tmp) = NULL;
    caml_failwith(msg);
  }
  if (r > Bsize_wsize(Max_wosize) - 1) {
    free(tmp);
    TmpBuf_val(v_tmp) = NULL;
    caml_invalid_argument("Navette_zstd: compressed output exceeds max_string_length");
  }
  res = caml_alloc_initialized_string(r, (const char *)tmp);
  free(tmp);
  TmpBuf_val(v_tmp) = NULL;
  CAMLreturn(res);
}
