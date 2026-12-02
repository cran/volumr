// Deflate with the parameters the browser payload is written with: level 9, a
// 32 kB window, memory level 9 and strategy 1, which is Z_FILTERED. The
// strategy and the memory level are not reachable through memCompress() or
// gzfile(), and both change the byte stream, so the encoder lives here.
#include <Rcpp.h>
#include <zlib.h>
#include <cstring>

//' Deflate a byte vector with fixed parameters
//'
//' @param src Raw vector to compress.
//' @param level Compression level, 0 to 9.
//' @param mem_level Memory level, 1 to 9.
//' @param strategy Deflate strategy; 1 is Z_FILTERED.
//' @return A raw vector holding one zlib stream.
//' @noRd
// [[Rcpp::export]]
Rcpp::RawVector deflate_zlib(Rcpp::RawVector src, int level = 9,
                             int mem_level = 9, int strategy = 1) {
  z_stream zs;
  std::memset(&zs, 0, sizeof(zs));
  int rc = deflateInit2(&zs, level, Z_DEFLATED, 15, mem_level, strategy);
  if (rc != Z_OK) Rcpp::stop("deflateInit2 failed with code %d", rc);
  uLong cap = deflateBound(&zs, (uLong) src.size());
  Rcpp::RawVector out(cap);
  zs.next_in = (Bytef *) &src[0];
  zs.avail_in = (uInt) src.size();
  zs.next_out = (Bytef *) &out[0];
  zs.avail_out = (uInt) cap;
  rc = deflate(&zs, Z_FINISH);
  if (rc != Z_STREAM_END) { deflateEnd(&zs); Rcpp::stop("deflate failed with code %d", rc); }
  uLong n = zs.total_out;
  deflateEnd(&zs);
  Rcpp::RawVector res(n);
  std::copy(out.begin(), out.begin() + n, res.begin());
  return res;
}

//' Version of the zlib the package is linked against
//' @return A string.
//' @noRd
// [[Rcpp::export]]
std::string zlib_runtime_version() { return std::string(zlibVersion()); }
