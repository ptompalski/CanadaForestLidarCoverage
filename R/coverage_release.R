coverage_fingerprints <- function(paths) {
  vapply(paths, function(path) {
    coverage <- sf::st_read(path, quiet = TRUE)
    attrs <- as.data.frame(sf::st_drop_geometry(coverage))
    geometry <- sf::st_as_binary(sf::st_geometry(coverage))
    rows <- vapply(seq_along(geometry), function(i) {
      digest::digest(
        list(as.list(attrs[i, , drop = FALSE]), geometry[[i]]),
        algo = "xxhash64"
      )
    }, character(1))
    digest::digest(
      list(sf::st_crs(coverage)$wkt, names(attrs), sort(rows)),
      algo = "sha256"
    )
  }, character(1), USE.NAMES = FALSE)
}

publish_coverage <- function(working, fingerprints, templates, date = Sys.Date()) {
  stopifnot(length(working) == length(fingerprints), length(working) == length(templates))

  dates <- coverage_release_dates(templates)
  if (length(dates)) {
    latest <- sprintf(templates, dates[[1]])
    if (identical(coverage_fingerprints(latest), fingerprints)) {
      return(latest)
    }
  }

  stamp <- format(date, "%Y%m%d")
  if (length(dates) && stamp < dates[[1]]) {
    stop("Cannot publish coverage before the latest release: ", dates[[1]], call. = FALSE)
  }
  paths <- sprintf(templates, stamp)
  dirs <- dirname(paths)
  fs::dir_create(dirs)
  staged <- vapply(dirs, function(dir) tempfile(tmpdir = dir), character(1))
  on.exit(unlink(staged), add = TRUE)
  if (!all(file.copy(working, staged))) {
    stop("Could not stage coverage release ", stamp, call. = FALSE)
  }
  # Install companions before the primary file used to discover releases.
  for (i in rev(seq_along(paths))) {
    if (!file.rename(staged[[i]], paths[[i]])) {
      stop("Could not publish coverage file: ", paths[[i]], call. = FALSE)
    }
  }
  paths
}

coverage_release_dates <- function(templates) {
  date_glob <- strrep("[0-9]", 8)
  files <- Sys.glob(sprintf(templates[[1]], date_glob))
  dates <- coverage_release_stamp(files)
  complete <- vapply(dates, function(date) all(file.exists(sprintf(templates, date))), logical(1))
  sort(dates[complete], decreasing = TRUE)
}

coverage_release_stamp <- function(paths) {
  files <- basename(paths)
  regmatches(files, regexpr("[0-9]{8}", files))
}
