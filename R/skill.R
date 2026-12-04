# Skill metrics (same definitions as MRB_SM utils/sm_skill): ubRMSE, RMSE, bias = est - obs,
# R, anomaly R (anomalies from a +/-30-day pooled day-of-year climatology).

clim_pooled <- function(date, x, win = 30) {
  doy <- as.integer(format(date, "%j"))
  ok  <- !is.na(x)
  s <- numeric(366); n <- numeric(366)
  if (any(ok)) {
    st <- tapply(x[ok], doy[ok], sum)
    nt <- tapply(x[ok], doy[ok], length)
    s[as.integer(names(st))] <- st
    n[as.integer(names(nt))] <- nt
  }
  cl <- vapply(1:366, function(d) {
    i <- ((d - 1 + (-win:win)) %% 366) + 1
    if (sum(n[i]) > 0) sum(s[i]) / sum(n[i]) else NA_real_
  }, numeric(1))
  cl[doy]
}

skill <- function(obs, est, mask, obs_clim = NULL, est_clim = NULL) {
  out <- c(n = sum(mask), ubRMSE = NA, RMSE = NA, bias = NA, R = NA, anomR = NA)
  if (sum(mask) < 3) return(out)
  o <- obs[mask]; e <- est[mask]
  out["bias"]   <- mean(e - o)
  out["RMSE"]   <- sqrt(mean((e - o)^2))
  out["ubRMSE"] <- sqrt(mean(((e - mean(e)) - (o - mean(o)))^2))
  out["R"]      <- suppressWarnings(stats::cor(o, e))
  if (!is.null(obs_clim) && !is.null(est_clim)) {
    ao <- o - obs_clim[mask]; ae <- e - est_clim[mask]
    k  <- !is.na(ao) & !is.na(ae)
    if (sum(k) >= 3) out["anomR"] <- suppressWarnings(stats::cor(ao[k], ae[k]))
  }
  out
}

format_skill <- function(sk) {
  f3 <- function(x) ifelse(is.na(x), "-", sprintf("%.3f", x))
  f2 <- function(x) ifelse(is.na(x), "-", sprintf("%.2f", x))
  c(sprintf("%d", as.integer(sk[["n"]])), f3(sk[["ubRMSE"]]), f3(sk[["RMSE"]]),
    ifelse(is.na(sk[["bias"]]), "-", sprintf("%+.3f", sk[["bias"]])), f2(sk[["R"]]), f2(sk[["anomR"]]))
}

SKILL_LABELS <- c("Days scored", "ubRMSE (m³/m³)", "RMSE (m³/m³)",
                  "Bias, lifted − obs (m³/m³)", "R", "Anomaly R")
