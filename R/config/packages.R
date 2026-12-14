pipeline_attached_packages <- c(
  "tidyverse", "sf", "magrittr", "terra", "extrafont", "viridis",
  "MetBrewer", "glue", "patchwork", "units", "ggnewscale", "ggspatial",
  "shadowtext", "png", "tidyterra", "ggpattern", "knitr", "fs", "lwgeom",
  "smoothr"
)

# Packages used via ::, in Quarto documents, or by rendering helpers.
pipeline_required_packages <- c(
  pipeline_attached_packages,
  "curl", "DBI", "digest", "ggfx", "ggiraph", "ggtext", "ggthemes", "gifski",
  "htmltools", "jsonlite", "lidR", "magick", "nngeo", "quarto", "RColorBrewer",
  "rmapshaper", "rmarkdown", "RSQLite", "rsvg", "targets"
)

load_pipeline_packages <- function() {
  for (package in pipeline_attached_packages) {
    library(package, character.only = TRUE)
  }
}

pipeline_package_issues <- function(workers = 1L) {
  packages <- pipeline_required_packages
  if (workers > 1L) {
    packages <- c(packages, "crew")
  }

  issues <- vapply(packages, function(package) {
    tryCatch({
      loadNamespace(package)
      ""
    }, error = conditionMessage)
  }, character(1))
  issues[nzchar(issues)]
}

check_pipeline_dependencies <- function(workers = 1L) {
  issues <- pipeline_package_issues(workers)
  if (length(issues)) {
    stop(
      "Pipeline dependencies could not be loaded:\n",
      paste0("  ", names(issues), ": ", issues, collapse = "\n"),
      "\nInstall or repair these packages in the R library used to run targets.",
      if ("crew" %in% names(issues)) "\nFor a sequential run, set TARGETS_WORKERS=1.",
      call. = FALSE
    )
  }

  quarto_path <- quarto::quarto_path(normalize = FALSE)
  if (is.null(quarto_path) || !file.exists(quarto_path)) {
    stop("Quarto CLI not found. Install Quarto or add it to PATH.", call. = FALSE)
  }

  invisible(TRUE)
}
