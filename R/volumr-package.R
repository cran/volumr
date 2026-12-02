#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @useDynLib volumr, .registration = TRUE
#' @importFrom Rcpp sourceCpp
## usethis namespace: end
NULL

# Column names used inside ggplot2::aes(), which R CMD check cannot see.
utils::globalVariables(c("lon", "lat", "value", "depth", "lo", "mid", "hi",
                         "coverage", "code", "error", "bytes", "level", "kb",
                         "max_error", "mean_error"))
