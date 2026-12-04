# Embedded example stations: data/stations/stations_meta.csv + data/stations/<code>.csv
# (made by prep/00_extract_example_stations.R).
load_stations <- function(dir = "data/stations") {
  meta_f <- file.path(dir, "stations_meta.csv")
  if (!file.exists(meta_f)) return(NULL)
  meta <- utils::read.csv(meta_f, stringsAsFactors = FALSE)
  for (v in c("lat", "lon", "elevation_m")) {
    meta[[v]] <- if (v %in% names(meta)) suppressWarnings(as.numeric(meta[[v]])) else NA_real_
  }
  if (!"state" %in% names(meta)) meta$state <- ""
  if (all(is.na(meta$lat) | is.na(meta$lon))) {
    warning("stations_meta.csv has no lat/lon - the map will show no stations. Fill lat and lon by hand.")
  }
  need <- c("date", "sm5_obs", "sm10", "sm20", "precip_mm")
  data <- lapply(stats::setNames(meta$code, meta$code), function(cd) {
    d <- utils::read.csv(file.path(dir, paste0(cd, ".csv")), stringsAsFactors = FALSE)
    miss <- setdiff(need, names(d))
    if (length(miss)) stop(cd, ".csv is missing columns: ", paste(miss, collapse = ", "))
    d$date <- as.Date(d$date)
    full <- data.frame(date = seq(min(d$date), max(d$date), by = "day"))
    d <- merge(full, d, by = "date", all.x = TRUE)
    d[order(d$date), , drop = FALSE]
  })
  list(meta = meta, data = data)
}

# Years that can be a test year: >= min_days May-Oct days with observed SM5 and SM10.
eval_years <- function(d, min_days = 60) {
  s   <- in_season(d$date) & !is.na(d$sm5_obs) & !is.na(d$sm10)
  tab <- table(format(d$date[s], "%Y"))
  names(tab)[tab >= min_days]
}
