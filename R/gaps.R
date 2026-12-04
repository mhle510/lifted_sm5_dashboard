# Experiment generators (paper Section 2.2). All return a logical vector is_gap
# over a complete daily date sequence: TRUE = SM5 withheld (assumed not available).

in_season <- function(date, months = SEASON_MONTHS) as.integer(format(date, "%m")) %in% months

# Proxy: station has no SM5 at all.
make_proxy <- function(date) rep(TRUE, length(date))

# Long gap: the whole May-Oct season of one year is withheld.
make_long_gap <- function(date, year) {
  as.integer(format(date, "%Y")) == year & in_season(date)
}

# Short gap: n_seg random, non-overlapping 3-week (len-day) windows inside May-Oct of `year`.
# A window is eligible only if it holds >= min_obs observed SM5 days (so it can be scored).
make_short_gap <- function(date, obs, year, n_seg = 1, len = 21, min_obs = 15, seed = 1) {
  is_gap <- rep(FALSE, length(date))
  idx    <- which(as.integer(format(date, "%Y")) == year & in_season(date))
  if (length(idx) < len) return(is_gap)
  last   <- max(idx)
  starts <- idx[idx + len - 1 <= last]
  nobs   <- vapply(starts, function(s) sum(!is.na(obs[s:(s + len - 1)])), integer(1))
  starts <- starts[nobs >= min_obs]
  set.seed(seed)
  for (k in seq_len(n_seg)) {
    if (!length(starts)) break
    s <- starts[sample.int(length(starts), 1)]
    is_gap[s:(s + len - 1)] <- TRUE
    starts <- starts[abs(starts - s) >= len]   # keep windows apart
  }
  is_gap
}

# Days that are scored: withheld, in May-Oct, with observed SM5 and a lifted value.
score_mask <- function(date, is_gap, obs, est) {
  is_gap & in_season(date) & !is.na(obs) & !is.na(est)
}
