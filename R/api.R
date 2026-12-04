# Antecedent precipitation index: API_t = sum_{i=0..n-1} k^i * P_(t-i)
# precip: daily series on a complete daily date sequence; missing P = 0 (as in the pipeline).
# First n-1 days are NA (incomplete window).
compute_api <- function(precip, k = 0.91, n = 34) {
  p <- precip
  p[is.na(p)] <- 0
  n <- as.integer(round(n))
  w <- k^(0:(n - 1))
  as.numeric(stats::filter(p, w, method = "convolution", sides = 1))
}
