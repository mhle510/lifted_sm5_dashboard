#!/usr/bin/env Rscript
# -----------------------------------------------------------------------------
# NLDAS-3 daily precipitation (Rainf, mm/day) -> one NetCDF per year,
# cropped to the Missouri River Basin box lon [-114.5, -89.5], lat [36.5, 50].
#
# Usage (one year per call; run 2015..2025 as a SLURM array):
#   source paths.local.sh            # sets NLDAS3_DAILY_DIR, NLDAS3_FILE_TEMPLATE, NLDAS3_OUT_DIR
#   Rscript 01_make_nldas3_rainf_mrb_nc.R 2015 [out_dir]
# Machine-specific paths live only in paths.local.sh (git-ignored); see paths.example.sh.
#
# Output: <out_dir>/nldas3_rainf_daily_mrb_<YYYY>.nc
#   Rainf(lon, lat, time), int16, scale_factor 0.1 (0.1 mm steps, max 3276.7 mm)
#   chunks lon 16 x lat 16 x time = days in year  -> fast point time series
#   <out_dir>/nldas3_rainf_daily_mrb_<YYYY>_log.csv  (per-day checks)
# -----------------------------------------------------------------------------
suppressPackageStartupMessages({
  library(lisfR)
  library(terra)
  library(ncdf4)
})

args    <- commandArgs(trailingOnly = TRUE)
YEAR    <- as.integer(args[1])
OUT_DIR <- if (length(args) >= 2) args[2] else Sys.getenv("NLDAS3_OUT_DIR")

IN_ROOT  <- Sys.getenv("NLDAS3_DAILY_DIR")       # folder with YYYYMM/ subfolders
TEMPLATE <- Sys.getenv("NLDAS3_FILE_TEMPLATE")   # file name with YYYYMMDD, e.g. "<name>.AYYYYMMDD.<ver>.nc"
if (!nzchar(IN_ROOT) || !nzchar(TEMPLATE) || !nzchar(OUT_DIR)) {
  stop("Set NLDAS3_DAILY_DIR, NLDAS3_FILE_TEMPLATE and NLDAS3_OUT_DIR (source paths.local.sh).")
}
XLIM    <- c(-114.5, -89.5)
YLIM    <- c(36.5, 50)
VAR     <- "Rainf"          # daily file, already mm/day (kg m-2)
SCALE   <- 0.1              # stored value * 0.1 = mm/day
FILL    <- -32768L
CHUNK_XY <- 16L

stopifnot(!is.na(YEAR), YEAR %in% 2015:2025)
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

days    <- seq(as.Date(sprintf("%d-01-01", YEAR)), as.Date(sprintf("%d-12-31", YEAR)), by = "day")
nday    <- length(days)
file_of <- function(d) file.path(IN_ROOT, format(d, "%Y%m"),
                                 sub("YYYYMMDD", format(d, "%Y%m%d"), TEMPLATE, fixed = TRUE))
files   <- vapply(days, file_of, character(1))

read_day <- function(f) {
  r <- nc_to_raster(f, var_names = VAR, nc_type = "lis")
  if (!inherits(r, "SpatRaster")) r <- terra::rast(r)
  r <- r[[1]]
  terra::crop(r, terra::ext(XLIM[1], XLIM[2], YLIM[1], YLIM[2]), snap = "out")
}

# ---- grid template from the first existing file -----------------------------
first <- which(file.exists(files))[1]
if (is.na(first)) stop("No input files found for ", YEAR)
tmpl  <- read_day(files[first])
nlon  <- ncol(tmpl); nlat <- nrow(tmpl)
lon   <- terra::xFromCol(tmpl, seq_len(nlon))
lat   <- rev(terra::yFromRow(tmpl, seq_len(nlat)))      # ascending (south -> north)
message(sprintf("Grid: %d lon x %d lat, res %.4f x %.4f, lon %.3f..%.3f, lat %.3f..%.3f",
                nlon, nlat, res(tmpl)[1], res(tmpl)[2], min(lon), max(lon), min(lat), max(lat)))
same_grid <- function(r) ncol(r) == nlon && nrow(r) == nlat &&
  isTRUE(all.equal(as.vector(ext(r)), as.vector(ext(tmpl)), tolerance = 1e-6))

# ---- read the whole year into memory (integer array lon x lat x day) --------
# 2501 x 1351 x 366 integers ~ 4.9 GB; written in strips below. Job asks for 48 GB.
arr <- array(FILL, dim = c(nlon, nlat, nday))
log <- data.frame(date = days, file_found = FALSE, n_na = NA_integer_,
                  n_neg = NA_integer_, mean_mm = NA_real_, max_mm = NA_real_)

for (i in seq_len(nday)) {
  f <- files[i]
  if (!file.exists(f)) { message("MISSING: ", f); next }
  r <- read_day(f)
  if (!same_grid(r)) stop("Grid changed on ", days[i], ": ", f)
  m <- terra::as.matrix(r, wide = TRUE)                 # rows north -> south
  m <- t(m[nlat:1, , drop = FALSE])                     # -> lon x lat (lat ascending)
  log$file_found[i] <- TRUE
  log$n_na[i]       <- sum(is.na(m))
  log$n_neg[i]      <- sum(m < 0, na.rm = TRUE)
  m[!is.na(m) & m < 0] <- 0                             # tiny negatives from interpolation
  log$mean_mm[i]    <- mean(m, na.rm = TRUE)
  log$max_mm[i]     <- max(m, na.rm = TRUE)
  if (log$max_mm[i] > 3276) warning("Value > 3276 mm on ", days[i], " will be capped")
  v <- round(pmin(m, 3276.7) / SCALE)
  v[is.na(v)] <- FILL
  arr[, , i] <- as.integer(v)
  if (i %% 30 == 0) message(sprintf("%s  mean %.2f  max %.1f mm", days[i], log$mean_mm[i], log$max_mm[i]))
}

# ---- write NetCDF ------------------------------------------------------------
out_nc  <- file.path(OUT_DIR, sprintf("nldas3_rainf_daily_mrb_%d.nc", YEAR))
d_lon   <- ncdim_def("lon", "degrees_east",  lon)
d_lat   <- ncdim_def("lat", "degrees_north", lat)
d_time  <- ncdim_def("time", "days since 2015-01-01 00:00:00",
                     as.numeric(days - as.Date("2015-01-01")), unlim = TRUE, calendar = "standard")
v_rain  <- ncvar_def("Rainf", "mm day-1", list(d_lon, d_lat, d_time), missval = FILL,
                     longname = "Daily total precipitation (NLDAS-3 forcing)", prec = "short",
                     compression = 4, chunksizes = c(CHUNK_XY, CHUNK_XY, nday))

nc <- nc_create(out_nc, v_rain, force_v4 = TRUE)
# Write in latitude strips (multiple of the 16-cell chunk) to keep memory low:
# writing the whole year at once makes ncdf4 copy the full array (OOM at 32 GB).
BAND <- 10L * CHUNK_XY
for (j0 in seq(1L, nlat, by = BAND)) {
  nj <- min(BAND, nlat - j0 + 1L)
  ncvar_put(nc, v_rain, arr[, j0:(j0 + nj - 1L), , drop = FALSE],
            start = c(1L, j0, 1L), count = c(nlon, nj, nday))
}
rm(arr); invisible(gc())
ncatt_put(nc, "Rainf", "scale_factor", SCALE, prec = "double")
ncatt_put(nc, "Rainf", "add_offset",   0,     prec = "double")
ncatt_put(nc, "lon",  "standard_name", "longitude")
ncatt_put(nc, "lat",  "standard_name", "latitude")
ncatt_put(nc, "time", "standard_name", "time")
ncatt_put(nc, 0, "title",       "NLDAS-3 daily precipitation, Missouri River Basin box")
ncatt_put(nc, 0, "source",      "NLDAS-3 daily forcing, variable Rainf")
ncatt_put(nc, 0, "domain",      sprintf("lon %.2f..%.2f, lat %.2f..%.2f", XLIM[1], XLIM[2], YLIM[1], YLIM[2]))
ncatt_put(nc, 0, "period",      sprintf("%s to %s", min(days), max(days)))
ncatt_put(nc, 0, "missing_days", sum(!log$file_found))
ncatt_put(nc, 0, "Conventions", "CF-1.8")
ncatt_put(nc, 0, "history",     paste(Sys.time(), "created by 01_make_nldas3_rainf_mrb_nc.R (MRB_SM lifted SM5 dashboard)"))
nc_close(nc)

write.csv(log, sub("\\.nc$", "_log.csv", out_nc), row.names = FALSE)
message(sprintf("Done %d: %d/%d days found, file %s (%.0f MB)",
                YEAR, sum(log$file_found), nday, out_nc, file.size(out_nc) / 2^20))
