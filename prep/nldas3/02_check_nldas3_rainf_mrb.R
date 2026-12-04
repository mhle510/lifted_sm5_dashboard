#!/usr/bin/env Rscript
# Quick checks of the yearly NLDAS-3 Rainf files + point extraction / API at the 4 example stations.
# Usage: Rscript 02_check_nldas3_rainf_mrb.R <dir_with_yearly_nc> <stations_csv: site_id,lat,lon>
suppressPackageStartupMessages(library(ncdf4))
args  <- commandArgs(trailingOnly = TRUE)
DIR   <- args[1]; STN <- read.csv(args[2])
files <- sort(list.files(DIR, "^nldas3_rainf_daily_mrb_\\d{4}\\.nc$", full.names = TRUE))

extract_point <- function(f, lat0, lon0) {
  nc  <- nc_open(f); on.exit(nc_close(nc))
  lon <- ncvar_get(nc, "lon"); lat <- ncvar_get(nc, "lat")
  ix  <- which.min(abs(lon - lon0)); iy <- which.min(abs(lat - lat0))
  p   <- ncvar_get(nc, "Rainf", start = c(ix, iy, 1), count = c(1, 1, -1))   # scale applied
  t   <- as.Date("2015-01-01") + ncvar_get(nc, "time")
  data.frame(date = t, precip_mm = as.numeric(p))
}
api <- function(p, k = 0.91, n = 34) {                  # API_t = sum_{i=0..33} k^i P_(t-i), missing P = 0
  p[is.na(p)] <- 0
  as.numeric(stats::filter(p, k^(0:(n - 1)), sides = 1))
}

# 1) files, days, missing days
for (f in files) {
  nc <- nc_open(f)
  cat(basename(f), "days:", nc$dim$time$len, "missing_days attr:", ncatt_get(nc, 0, "missing_days")$value, "\n")
  nc_close(nc)
}

# 2) point series + API at the stations; API mean/SD vs paper constants (20.468 / 17.759, NLDAS-2)
out <- do.call(rbind, lapply(seq_len(nrow(STN)), function(i) {
  s <- do.call(rbind, lapply(files, extract_point, lat0 = STN$lat[i], lon0 = STN$lon[i]))
  s$api <- api(s$precip_mm); s$site_id <- STN$site_id[i]; s
}))
mayoct <- as.integer(format(out$date, "%m")) %in% 5:10
print(aggregate(cbind(precip_mm, api) ~ site_id, out[mayoct, ], function(x) round(c(mean = mean(x), sd = sd(x)), 2)))
cat("Paper API scaling (NLDAS-2, 2017-2024): mean 20.468, SD 17.759\n")
write.csv(out, file.path(DIR, "check_points_precip_api.csv"), row.names = FALSE)
