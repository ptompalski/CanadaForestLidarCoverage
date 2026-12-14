qc_lidar_latest_dates <- function(dates) {
  date_groups <- unique(dates)
  latest <- vapply(strsplit(date_groups, ",", fixed = TRUE), function(x) {
    x <- trimws(x)
    if (!length(x) || !all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x))) {
      stop("Quebec LiDAR tile index contains a missing or unexpected acquisition date.", call. = FALSE)
    }
    max(x)
  }, character(1))
  latest[match(dates, date_groups)]
}
