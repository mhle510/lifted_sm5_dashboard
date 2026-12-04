#!/usr/bin/env Rscript
# -----------------------------------------------------------------------------
# Extract the four example stations from the MRB_SM harmonized dataset.
# Run where the harmonized files are, from the repo root:
#
#   Rscript prep/00_extract_example_stations.R <harmonized_root>
#
# <harmonized_root> = the threshold_1km_umrb folder of the harmonized in situ dataset.
#
# Writes data/stations/stations_meta.csv and data/stations/<CODE>.csv with columns
#   date, sm5_obs, sm5_flag, sm10, sm20, precip_mm, api
#   sm5_obs : SM5 with sm_flag == 0 only (observed; lifted 70/71 and gap-filled days are NA)
#   sm10/20 : QC'd values, sm_flag in 0, 10, 50, 340
#   precip_mm, api : pipeline file climate/api_imerg_040deg.csv
# -----------------------------------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) stop("Usage: Rscript prep/00_extract_example_stations.R <harmonized_root> [out_dir]")
ROOT <- args[1]
OUT  <- if (length(args) >= 2) args[2] else "data/stations"

CODES     <- c("CFCM8", "SEEN8", "BYMW4", "CTWS2")        # paper Fig. 6
YEARS     <- 2015:2025
OBS_FLAGS <- 0
QC_FLAGS  <- c(0, 10, 50, 340)
STATE     <- c(M8 = "MT", N8 = "ND", W4 = "WY", S2 = "SD")

dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
rd <- function(f) {
  if (requireNamespace("data.table", quietly = TRUE)) {
    as.data.frame(data.table::fread(f, showProgress = FALSE))
  } else utils::read.csv(f, stringsAsFactors = FALSE)
}
match_code <- function(site_id) {
  out <- rep(NA_character_, length(site_id))
  for (cd in CODES) out[grepl(paste0("(^|_)", cd, "$"), site_id)] <- cd
  out
}

read_depth <- function(depth) {
  dir <- file.path(ROOT, sprintf("depth_%03dcm", depth))
  fs  <- file.path(dir, sprintf("depth_%03dcm_%d.csv", depth, YEARS))
  fs  <- fs[file.exists(fs)]
  if (!length(fs)) stop("No yearly files found in ", dir)
  x <- do.call(rbind, lapply(fs, function(f) {
    d <- rd(f)
    d$code <- match_code(d$site_id)
    d[!is.na(d$code), c("site_id", "network", "code", "date", "sm_qaqc", "sm_flag")]
  }))
  x$date <- as.Date(x$date)
  x
}

message("Reading 5, 10, 20 cm files from ", ROOT)
s5  <- read_depth(5)
s10 <- read_depth(10)
s20 <- read_depth(20)

api_f <- file.path(ROOT, "climate", "api_imerg_040deg.csv")
if (!file.exists(api_f)) stop("API file not found: ", api_f, " (run compute_api_imerg.R first)")
api <- rd(api_f)
api$date <- as.Date(api$date)

# ---- site metadata (lat/lon): first meta file that has them ----------------
meta_files <- file.path(ROOT, c("meta_final.csv", "meta_site.csv", "meta_sites.csv", "meta_depth.csv", "meta.csv"))
meta_files <- meta_files[file.exists(meta_files)]
find_col <- function(nm, pattern) { i <- grep(pattern, nm, ignore.case = TRUE); if (length(i)) nm[i[1]] else NA }
site_meta <- NULL
for (f in meta_files) {
  m  <- rd(f)
  if (!"site_id" %in% names(m)) { message(basename(f), ": no site_id column, skipped"); next }
  la <- find_col(names(m), "^lat"); lo <- find_col(names(m), "^lon")
  if (!is.na(la) && !is.na(lo) && "site_id" %in% names(m)) {
    el <- find_col(names(m), "^elev")
    site_meta <- data.frame(site_id = m$site_id, lat = m[[la]], lon = m[[lo]],
                            elevation_m = if (is.na(el)) NA else m[[el]])
    site_meta <- site_meta[!duplicated(site_meta$site_id), ]
    message("Coordinates from ", basename(f), " (columns ", la, ", ", lo, ")")
    break
  }
}
if (is.null(site_meta)) warning("No lat/lon found in ", paste(basename(meta_files), collapse = ", "),
                                ". Fill lat/lon in stations_meta.csv by hand.")

dec_f <- file.path(ROOT, "lifted_sm5_evaluation", "lift_station_decision.csv")
dec   <- if (file.exists(dec_f)) rd(dec_f) else NULL
md_f  <- file.path(ROOT, "meta_depth.csv")
mdep  <- if (file.exists(md_f)) rd(md_f) else NULL

# ---- per station --------------------------------------------------------------
meta_out <- list()
for (cd in CODES) {
  cand <- unique(s5$site_id[s5$code == cd])
  if (!length(cand)) { warning("No 5 cm rows for ", cd, " - skipped"); next }
  nobs <- vapply(cand, function(s) sum(s5$site_id == s & s5$sm_flag %in% OBS_FLAGS & !is.na(s5$sm_qaqc)), numeric(1))
  sid  <- cand[which.max(nobs)]
  if (length(cand) > 1) message(cd, ": several site_ids (", paste(cand, collapse = ", "), "), using ", sid)

  pick <- function(x, flags) {
    x <- x[x$site_id == sid, ]
    x <- x[!duplicated(x$date), ]
    data.frame(date = x$date, value = ifelse(x$sm_flag %in% flags, x$sm_qaqc, NA), flag = x$sm_flag)
  }
  a5  <- pick(s5, OBS_FLAGS); a10 <- pick(s10, QC_FLAGS); a20 <- pick(s20, QC_FLAGS)
  ap  <- api[api$site_id == sid, c("date", "precip_mm", "api")]
  if (!nrow(ap)) warning(cd, ": no rows in ", basename(api_f), " for ", sid)

  rng  <- range(c(a5$date, a10$date, a20$date))
  out  <- data.frame(date = seq(rng[1], rng[2], by = "day"))
  out  <- merge(out, setNames(a5, c("date", "sm5_obs", "sm5_flag")), all.x = TRUE)
  out  <- merge(out, setNames(a10[, 1:2], c("date", "sm10")), all.x = TRUE)
  out  <- merge(out, setNames(a20[, 1:2], c("date", "sm20")), all.x = TRUE)
  out  <- merge(out, ap[!duplicated(ap$date), ], all.x = TRUE)
  out  <- out[order(out$date), ]
  utils::write.csv(out, file.path(OUT, paste0(cd, ".csv")), row.names = FALSE)

  sm   <- if (!is.null(site_meta)) site_meta[site_meta$site_id == sid, ] else NULL
  ld   <- NA
  if (!is.null(dec) && "site_id" %in% names(dec) && sid %in% dec$site_id) {
    dc <- find_col(names(dec), "decision"); if (!is.na(dc)) ld <- dec[[dc]][dec$site_id == sid][1]
  }
  if (is.na(ld) && !is.null(mdep) && "lift_decision" %in% names(mdep)) {
    v <- mdep$lift_decision[mdep$site_id == sid]; v <- v[!is.na(v) & v != ""]; if (length(v)) ld <- v[1]
  }
  meta_out[[cd]] <- data.frame(
    code = cd, site_id = sid, network = s5$network[s5$site_id == sid][1],
    state = unname(STATE[substr(cd, 4, 5)]),
    lat = if (length(sm) && nrow(sm)) sm$lat[1] else NA,
    lon = if (length(sm) && nrow(sm)) sm$lon[1] else NA,
    elevation_m = if (length(sm) && nrow(sm)) sm$elevation_m[1] else NA,
    lift_decision = ld,
    first_date = min(out$date), last_date = max(out$date),
    n_sm5_obs = sum(!is.na(out$sm5_obs)), n_sm10 = sum(!is.na(out$sm10)), n_sm20 = sum(!is.na(out$sm20)))
  message(sprintf("%s (%s): %s to %s, SM5 obs %d, SM10 %d, SM20 %d days",
                  cd, sid, min(out$date), max(out$date),
                  meta_out[[cd]]$n_sm5_obs, meta_out[[cd]]$n_sm10, meta_out[[cd]]$n_sm20))
}

meta_out <- do.call(rbind, meta_out)
utils::write.csv(meta_out, file.path(OUT, "stations_meta.csv"), row.names = FALSE)
message("Wrote ", nrow(meta_out), " stations to ", OUT)
