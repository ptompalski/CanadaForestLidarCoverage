# Run the targets pipeline.
#
# The pipeline itself is defined in _targets.R. This script is only a thin
# wrapper so it can be sourced from RStudio.

if (!requireNamespace("targets", quietly = TRUE)) {
  stop(
    "The targets package is not installed. Install it with install.packages('targets').",
    call. = FALSE
  )
}

# Use one worker by default because the spatial stages can be memory intensive.
workers_n <- 8 #suppressWarnings(as.integer(Sys.getenv("TARGETS_WORKERS", unset = "1")))
if (is.na(workers_n) || workers_n < 1L) {
  workers_n <- 1L
}
Sys.setenv(TARGETS_WORKERS = workers_n)

if (workers_n > 1L) {
  message("Running targets with ", workers_n, " local workers.")
} else {
  message("Running targets sequentially with 1 local worker.")
}

targets::tar_make()
