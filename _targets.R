# targets pipeline for the full Canada forest lidar coverage update.
#
# Run with source("R/__RUN_TARGETS.R") or targets::tar_make().
# Dated releases are published only when coverage products change.

target_workers <- suppressWarnings(as.integer(Sys.getenv("TARGETS_WORKERS", unset = "1")))
if (is.na(target_workers) || target_workers < 1L) {
  target_workers <- 1L
}

source("R/config/packages.R", local = TRUE)

suppressPackageStartupMessages({
  check_pipeline_dependencies(target_workers)
  library(targets)
  old_skip_project_theme <- Sys.getenv("SKIP_PROJECT_THEME", unset = NA_character_)
  Sys.setenv(SKIP_PROJECT_THEME = "true")
  source("R/0000_setup.R")
  if (is.na(old_skip_project_theme)) {
    Sys.unsetenv("SKIP_PROJECT_THEME")
  } else {
    Sys.setenv(SKIP_PROJECT_THEME = old_skip_project_theme)
  }
})

source("R/coverage_release.R", local = TRUE)
source("R/quebec_lidar.R", local = TRUE)

target_controller <- NULL
if (target_workers > 1L) {
  target_controller <- crew::crew_controller_local(
    workers = target_workers,
    seconds_idle = 300
  )
}

# R/0000_setup.R loads the project package stack. Keeping packages empty here
# prevents targets from re-attaching packages and printing startup messages.
tar_option_set(
  packages = character(),
  controller = target_controller
)

# Existing project scripts are still the unit of work. The targets below group
# them into stages so we can refactor individual scripts into functions later.
preprocess_scripts <- c(
  "R/1001_preprocess_AB.R",
  "R/1001_preprocess_BC.R",
  "R/1001_preprocess_NB.R",
  "R/1001_preprocess_NS.R",
  "R/1001_preprocess_ON.R",
  "R/1001_preprocess_PEI.R",
  "R/1001_preprocess_QC_v2.R",
  "R/1001_preprocess_SK.R",
  "R/1001_preprocess_GC.R"
)

processing_no_overlaps_scripts <- "R/1100_combineAll_noOverlaps.R"
processing_with_overlaps_scripts <- "R/1500_combineALL_withOverlaps.R"

core_source_files <- c(
  "R/0000_setup.R",
  "R/config/packages.R",
  "R/config/paths.R",
  "R/config/reference_tables.R",
  list.files("R/functions", pattern = "\\.R$", full.names = TRUE)
)

plot_source_files <- c(
  core_source_files,
  "R/config/theme.R"
)

# BC publishes dated status shapefiles inside a ZIP with a stable URL.
bc_status_url <- "https://nrs.objectstore.gov.bc.ca/sihgte/FAIB_ProvLidarForestProduct_Distribution/Provincial_ALS_Status.zip"
bc_status_dir <- "layers/source_layers/BC"
bc_status_archive <- file.path(bc_status_dir, "Provincial_ALS_Status.zip")
bc_status_metadata_file <- file.path(bc_status_dir, "Provincial_ALS_Status_headers.json")

# GeoNB publishes the New Brunswick lidar index as a ZIP download. The HEAD
# request is cheap and lets us detect remote changes without downloading the ZIP.
nb_lidar_index_url <- "https://geonb.snb.ca/downloads/lidar_index/geonb_li-idl_shp.zip"
nb_lidar_index_dir <- "layers/source_layers/NB"
nb_lidar_index_metadata_file <- file.path(
  nb_lidar_index_dir,
  "geonb_li-idl_shp_headers.json"
)
nb_lidar_index_files <- c(
  cgvd2013 = file.path(nb_lidar_index_dir, "geonb_li_idl_cgvd2013.shp")
)
nb_lidar_index_basenames <- c(
  "geonb_li_idl_cgvd2013"
)
nb_lidar_index_cgvd1928_file <- file.path(
  nb_lidar_index_dir,
  "geonb_li_idl_cgvd1928.shp"
)

# Ontario publishes the tile index behind an ArcGIS item and a direct GPKG
# download. The ArcGIS item exposes a modified timestamp that we can use as the
# lightweight update trigger without downloading the GeoPackage each run.
on_tile_index_item_url <- "https://www.arcgis.com/sharing/rest/content/items/bdba227fb9ef49d1aa787c2ea70aef61?f=json"
on_tile_index_download_url <- "https://download.fri.mnrf.gov.on.ca/api/api/Download/tile-index/FRI_Leaf_On_Tile_Index_GeoPackage/FRI_Leaf_On_Tile_Index_GeoPackage.gpkg"
on_tile_index_dir <- "layers/source_layers/ON"
on_tile_index_metadata_file <- file.path(
  on_tile_index_dir,
  "FRI_Leaf_On_Tile_Index_GeoPackage_remote.json"
)
on_tile_index_file <- file.path(
  on_tile_index_dir,
  "FRI_Leaf_On_Tile_Index_GeoPackage.gpkg"
)

qc_lidar_index_resource_url <- "https://www.donneesquebec.ca/recherche/api/3/action/resource_show?id=f979dbc2-85fa-40ff-a8ea-706731078589"
qc_lidar_index_dir <- "layers/source_layers/QC"
qc_lidar_index_archive <- file.path(qc_lidar_index_dir, "Index_lidar_GPKG.zip")
qc_lidar_index_metadata_file <- file.path(qc_lidar_index_dir, "Index_lidar_remote.json")
qc_lidar_index_file <- file.path(qc_lidar_index_dir, "Index_lidar_current.gpkg")
qc_lidar_legacy_path <- file.path(qc_lidar_index_dir, "INDEX_LiDAR.gpkg")

ab_frip_source_file_base <- file.path(
  "layers/source_layers/AB/shapfiles/FRIP",
  "LiDAR_AOI_Alberta_info_diss"
)
ab_frip_source_files <- paste0(
  ab_frip_source_file_base,
  c(".shp", ".dbf", ".shx", ".prj", ".cpg")
)

# Geo.ca publishes national LiDAR project metadata as a zipped file geodatabase.
# The metadata polygons include acquisition dates and aggregate density, so we
# use the archive headers as the update trigger and unpack only when changed.
gc_metadata_url <- "https://canelevation-lidar-point-clouds.s3-ca-central-1.amazonaws.com/pointclouds_nuagespoints/Metadata_PointCloud_NRCAN.gdb.zip"
gc_metadata_dir <- "layers/source_layers/GC"
gc_metadata_metadata_file <- file.path(
  gc_metadata_dir,
  "Metadata_PointCloud_NRCAN.gdb_headers.json"
)
gc_metadata_gdb_dir <- file.path(
  gc_metadata_dir,
  "Metadata_PointCloud_NRCAN.gdb"
)
gc_metadata_files <- c(gc_metadata_gdb_dir)

remote_file_metadata <- function(url) {
  response <- curl::curl_fetch_memory(
    url,
    handle = curl::new_handle(nobody = TRUE, followlocation = TRUE)
  )
  headers <- curl::parse_headers_list(response$headers)

  list(
    url = url,
    status_code = response$status_code,
    etag = unname(headers[["etag"]]),
    last_modified = unname(headers[["last-modified"]]),
    content_length = unname(headers[["content-length"]])
  )
}

arcgis_item_metadata <- function(url) {
  response <- curl::curl_fetch_memory(
    url,
    handle = curl::new_handle(followlocation = TRUE)
  )

  item <- jsonlite::fromJSON(rawToChar(response$content))

  list(
    url = url,
    id = unname(item$id),
    title = unname(item$title),
    modified = unname(item$modified),
    type = unname(item$type)
  )
}

qc_lidar_index_metadata <- function(resource_url) {
  response <- curl::curl_fetch_memory(resource_url)
  if (response$status_code != 200L) {
    stop("Quebec LiDAR catalogue check failed (HTTP ", response$status_code, ").", call. = FALSE)
  }
  item <- jsonlite::fromJSON(rawToChar(response$content))
  resource <- item$result
  if (!isTRUE(item$success) ||
      !identical(resource$format, "GPKG") ||
      length(resource$url) != 1L || !startsWith(resource$url, "https://")) {
    stop("Quebec LiDAR catalogue did not return the GeoPackage archive URL.", call. = FALSE)
  }

  metadata <- remote_file_metadata(resource$url)
  if (metadata$status_code != 200L ||
      (is.null(metadata$etag) && is.null(metadata$last_modified))) {
    stop("Quebec LiDAR archive did not return usable HTTP version metadata (HTTP ",
         metadata$status_code, ").", call. = FALSE)
  }
  metadata
}

extract_qc_lidar_index <- function(archive, dest_file) {
  members <- utils::unzip(archive, list = TRUE)$Name
  gpkg <- grep("\\.gpkg$", members, ignore.case = TRUE, value = TRUE)
  if (length(gpkg) != 1L) {
    stop("Expected one GeoPackage in the Quebec LiDAR archive.", call. = FALSE)
  }

  temp_dir <- tempfile(tmpdir = dirname(dest_file))
  fs::dir_create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)
  extracted <- utils::unzip(archive, files = gpkg, exdir = temp_dir, junkpaths = TRUE)
  sample <- sf::read_sf(extracted, query = "SELECT DATES_ACQUISITION FROM Index_Tuiles_LiDAR LIMIT 1")
  if (nrow(sample) != 1L) {
    stop("Quebec LiDAR tile index is empty.", call. = FALSE)
  }
  if (!file.rename(extracted, dest_file)) {
    stop("Could not install the Quebec LiDAR tile index at ", dest_file, ".", call. = FALSE)
  }

  dest_file
}

summarize_qc_lidar_acquisitions <- function(index_file) {
  tiles <- sf::read_sf(
    index_file,
    query = paste(
      "SELECT DATES_ACQUISITION, COUNT(*) AS tiles",
      "FROM Index_Tuiles_LiDAR GROUP BY DATES_ACQUISITION"
    )
  )
  latest_dates <- qc_lidar_latest_dates(tiles$DATES_ACQUISITION)

  tiles |>
    dplyr::mutate(year = as.integer(substr(latest_dates, 1, 4)), latest_date = latest_dates) |>
    dplyr::group_by(year) |>
    dplyr::summarise(tiles = sum(tiles), latest_date = max(latest_date), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(year))
}

same_remote_metadata <- function(x, y, fields = c("url", "etag", "last_modified", "content_length")) {
  identical(x[fields], y[fields])
}

download_remote_file <- function(url, dest_file) {
  try_download <- function(expr) {
    tryCatch(
      {
        force(expr)
        TRUE
      },
      error = function(e) FALSE,
      warning = function(w) FALSE
    )
  }

  ok <- try_download(
    download.file(url, dest_file, mode = "wb", quiet = TRUE)
  )

  if (ok && file.exists(dest_file) && file.info(dest_file)$size > 0) {
    return(dest_file)
  }

  handle <- curl::new_handle(
    followlocation = TRUE,
    ssl_verifypeer = FALSE,
    ssl_verifyhost = FALSE
  )
  curl::curl_download(url, dest_file, mode = "wb", quiet = TRUE, handle = handle)

  dest_file
}

download_zip_if_changed <- function(
  url,
  metadata,
  dest_dir,
  metadata_file,
  output_files,
  shapefile_basenames = character()
) {
  fs::dir_create(dest_dir)
  existing_metadata <- NULL

  if (file.exists(metadata_file)) {
    existing_metadata <- jsonlite::read_json(metadata_file, simplifyVector = TRUE)
  }

  outputs_exist <- all(file.exists(output_files))
  metadata_unchanged <- !is.null(existing_metadata) &&
    same_remote_metadata(metadata, existing_metadata)

  if (!outputs_exist || !metadata_unchanged) {
    temp_zip <- tempfile(fileext = ".zip")
    temp_dir <- tempfile()
    on.exit(unlink(c(temp_zip, temp_dir), recursive = TRUE, force = TRUE), add = TRUE)

    download_remote_file(url, temp_zip)
    utils::unzip(temp_zip, exdir = temp_dir, overwrite = TRUE)

    if (length(shapefile_basenames) == 0) {
      fs::dir_copy(temp_dir, dest_dir, overwrite = TRUE)
    } else {
      extracted_files <- list.files(temp_dir, recursive = TRUE, full.names = TRUE)

      for (shapefile_basename in shapefile_basenames) {
        basename_files <- extracted_files[
          tools::file_path_sans_ext(base::basename(extracted_files)) == shapefile_basename |
            tools::file_path_sans_ext(tools::file_path_sans_ext(base::basename(extracted_files))) == shapefile_basename
        ]

        if (length(basename_files) == 0) {
          stop("Could not find shapefile components for ", shapefile_basename, call. = FALSE)
        }

        file.copy(
          from = basename_files,
          to = file.path(dest_dir, base::basename(basename_files)),
          overwrite = TRUE
        )
      }
    }

    jsonlite::write_json(metadata, metadata_file, auto_unbox = TRUE, pretty = TRUE)
  }

  output_files
}

download_file_if_changed <- function(
  url,
  metadata,
  dest_file,
  metadata_file,
  compare_fields = c("url", "id", "modified"),
  adopt_existing = TRUE
) {
  fs::dir_create(fs::path_dir(dest_file))
  existing_metadata <- NULL

  if (file.exists(metadata_file)) {
    existing_metadata <- jsonlite::read_json(metadata_file, simplifyVector = TRUE)
  }

  output_exists <- file.exists(dest_file)
  metadata_unchanged <- !is.null(existing_metadata) &&
    same_remote_metadata(metadata, existing_metadata, fields = compare_fields)

  # First-run adoption: if the file is already present locally and metadata is
  # missing, trust the local file and seed the metadata snapshot without
  # forcing a re-download.
  if (adopt_existing && output_exists && is.null(existing_metadata)) {
    jsonlite::write_json(metadata, metadata_file, auto_unbox = TRUE, pretty = TRUE)
    return(dest_file)
  }

  if (!output_exists || !metadata_unchanged) {
    temp_file <- tempfile(fileext = fs::path_ext(dest_file))
    on.exit(unlink(temp_file, force = TRUE), add = TRUE)

    download_remote_file(url, temp_file)
    file.copy(temp_file, dest_file, overwrite = TRUE)
    jsonlite::write_json(metadata, metadata_file, auto_unbox = TRUE, pretty = TRUE)
  }

  dest_file
}

# Source a set of legacy scripts inside one target while temporarily setting
# environment variables for versioned inputs/outputs. Messages are suppressed to
# keep the targets log readable, but warnings and errors are still shown.
run_scripts_with_env <- function(scripts, env, output_files, input_files = character()) {
  invisible(input_files)

  old_values <- Sys.getenv(names(env), unset = NA_character_)
  names(old_values) <- names(env)

  on.exit({
    for (env_name in names(old_values)) {
      if (is.na(old_values[[env_name]])) {
        Sys.unsetenv(env_name)
      } else {
        do.call(Sys.setenv, as.list(setNames(old_values[[env_name]], env_name)))
      }
    }
  }, add = TRUE)

  do.call(Sys.setenv, as.list(env))

  target_env <- new.env(parent = globalenv())
  source("R/0000_setup.R", local = target_env)

  for (i in seq_along(scripts)) {
    script <- scripts[[i]]
    start_time <- Sys.time()
    message(sprintf("[%d/%d] Running %s", i, length(scripts), script))

    invisible(
      capture.output(
        suppressPackageStartupMessages(
          suppressMessages(source(script, local = target_env))
        )
      )
    )

    elapsed <- round(
      as.numeric(difftime(Sys.time(), start_time, units = "secs")),
      1
    )
    message(sprintf("[%d/%d] Finished %s in %s sec", i, length(scripts), script, elapsed))
  }

  output_files
}

# The update-log map compares the current main coverage layer to the previous
# dated coverage layer. This helper finds the previous layer without relying on
# "latest file" logic inside the map script.
previous_main_coverage_file <- function(current_file) {
  dates <- coverage_release_dates(main_release_templates[[1]])
  previous <- dates[dates < coverage_release_stamp(current_file)]
  sprintf(main_release_templates[[1]], head(previous, 1))
}

# Files created by the preprocessing stage. These paths are declared explicitly
# so targets can verify that the stage produced what downstream stages need.
preprocessed_outputs <- c(
  coverage_output_paths("AB")$file,
  coverage_output_paths("AB")$diss_file,
  coverage_output_paths("BC")$file,
  coverage_output_paths("BC")$diss_file,
  coverage_output_paths("GC")$file,
  coverage_output_paths("GC")$diss_file,
  coverage_output_paths("NB")$file,
  coverage_output_paths("NB")$diss_file,
  coverage_output_paths("NS")$file,
  coverage_output_paths("NS")$diss_file,
  file.path("layers/source_layers/ON", "ALS_ON_Y1_to_Y8_wDensity.gpkg"),
  coverage_output_paths("ON")$file,
  coverage_output_paths("ON")$diss_file,
  coverage_output_paths("PEI")$file,
  coverage_output_paths("PEI")$diss_file,
  coverage_output_paths("QC")$file,
  coverage_output_paths("QC")$diss_file,
  coverage_output_paths("SK")$file,
  coverage_output_paths("SK")$diss_file
)

preprocess_output_map <- list(
  preprocess_ab = c(
    coverage_output_paths("AB")$file,
    coverage_output_paths("AB")$diss_file
  ),
  preprocess_bc = c(
    coverage_output_paths("BC")$file,
    coverage_output_paths("BC")$diss_file
  ),
  preprocess_nb = c(
    coverage_output_paths("NB")$file,
    coverage_output_paths("NB")$diss_file
  ),
  preprocess_ns = c(
    coverage_output_paths("NS")$file,
    coverage_output_paths("NS")$diss_file
  ),
  preprocess_on = c(
    file.path("layers/source_layers/ON", "ALS_ON_Y1_to_Y8_wDensity.gpkg"),
    coverage_output_paths("ON")$file,
    coverage_output_paths("ON")$diss_file
  ),
  preprocess_pei = c(
    coverage_output_paths("PEI")$file,
    coverage_output_paths("PEI")$diss_file
  ),
  preprocess_qc = c(
    coverage_output_paths("QC")$file,
    coverage_output_paths("QC")$diss_file
  ),
  preprocess_sk = c(
    coverage_output_paths("SK")$file,
    coverage_output_paths("SK")$diss_file
  ),
  preprocess_gc = c(
    coverage_output_paths("GC")$file,
    coverage_output_paths("GC")$diss_file
  )
)

# The expensive processing stages write to stable paths. Date-stamped snapshots
# live separately so a release never overwrites the preceding comparison layer.
coverage_dir <- "layers/ALS_coverage_layer"
working_dir <- file.path(coverage_dir, "working")
coverage_main_file <- file.path(working_dir, "ALS_coverage_all.gpkg")
coverage_clipped_file <- "layers/ALS_coverage_all_2025_clipped.rds"
coverage_generalized_file <- file.path(working_dir, "ALS_coverage_all_generalized_v2.gpkg")
multitemporal_output_file <- file.path(working_dir, "ALS_coverage_multitemporal.gpkg")
overlap_output_file <- file.path(working_dir, "ALS_coverage_overlap.gpkg")

main_release_templates <- file.path(coverage_dir, c(
  "main/ALS_coverage_all_%s.gpkg",
  "generalized/ALS_coverage_all_%s_generalized_v2.gpkg"
))
overlap_release_templates <- file.path(coverage_dir, c(
  "multitemporal/ALS_coverage_multitemporal_%s.gpkg",
  "overlap/ALS_coverage_overlap_%s.gpkg"
))
main_working_gpkgs <- c(coverage_main_file, coverage_generalized_file)
overlap_working_gpkgs <- c(multitemporal_output_file, overlap_output_file)
map_coverage_env <- function(main, overlaps = NULL) {
  env <- c(COVERAGE_MAIN_FILE = main[[1]], COVERAGE_GENERALIZED_FILE = main[[2]])
  if (!is.null(overlaps)) {
    env <- c(env, MULTITEMPORAL_OUTPUT_FILE = overlaps[[1]], OVERLAP_OUTPUT_FILE = overlaps[[2]])
  }
  env
}
map_update_log_file <- function(current_file) {
  glue("img/UpdateLog/map_newAcquisitions_{ymd(coverage_release_stamp(current_file))}.png")
}

processing_no_overlaps_outputs <- c(
  main_working_gpkgs,
  coverage_clipped_file
)

map_main_outputs <- c(
  "img/map0_overview.png",
  "img/map1_ALS_coverage.png",
  "img/map2_ALS_density.png",
  "img/map3_ALS_AcquisitionYear.png",
  "img/map4_ALS_overlap.png",
  "img/map5_ALS_source.png"
)
map_focused_outputs <- c(
  "img/map2_ALS_density_focused1.png",
  "img/map3_ALS_AcquisitionYear_focused1.png",
  "img/map1_ALS_coverage_focused1.png",
  "img/map4_ALS_overlap_focus1.png",
  "img/map2_ALS_density_focused2.png",
  "img/map3_ALS_AcquisitionYear_focused2.png",
  "img/map1_ALS_coverage_focused2.png",
  "img/map4_ALS_overlap_focus2.png"
)
map_animation_frame_dir <- "img/animation_ALS_over_time_frames"
map_animation_outputs <- c(
  "img/animation_ALS_over_time.gif",
  map_animation_frame_dir
)

managed_unmanaged_outputs <- c(
  "layers/coverageManagedUnmanaged.rds",
  "layers/manage_unmanaged_byJurisdiction.rds"
)
table_summary_outputs <- c(
  "layers/Stats.rds",
  "layers/dataForTheFigure.rds"
)
table_over_time_outputs <- c(
  "layers/coverageOverTime.rds",
  "layers/dataForTheFigure_v3.rds"
)
summary_multitemporal_outputs <- "layers/summary_multitemporal_list.rds"
acquisition_area_over_time_outputs <- "layers/dataForTheFigure_v4.rds"

# Table/statistic outputs consumed by the Quarto pages.
table_outputs <- c(
  managed_unmanaged_outputs,
  table_summary_outputs,
  table_over_time_outputs,
  summary_multitemporal_outputs,
  acquisition_area_over_time_outputs
)

# Quarto pages and their rendered HTML outputs.
qmd_files <- list.files(pattern = "\\.qmd$", full.names = TRUE)
site_outputs <- file.path(
  "docs",
  paste0(tools::file_path_sans_ext(basename(qmd_files)), ".html")
)

list(
  # Track code files by stage. Keeping these narrow prevents a change in one
  # map/stat script from invalidating preprocessing and processing.
  tar_target(
    source_core_files,
    core_source_files,
    format = "file"
  ),
  tar_target(
    source_plot_files,
    plot_source_files,
    format = "file"
  ),
  tar_target(
    source_preprocessing_files,
    c(source_core_files, preprocess_scripts),
    format = "file"
  ),
  tar_target(
    source_processing_no_overlaps_files,
    c(source_core_files, processing_no_overlaps_scripts),
    format = "file"
  ),
  tar_target(
    source_processing_with_overlaps_files,
    c(source_core_files, processing_with_overlaps_scripts, on_hearst_2007_path),
    format = "file"
  ),
  tar_target(
    source_maps_main_files,
    c(source_plot_files, "R/2000_maps_setup.R", "R/2000_maps_main.R"),
    format = "file"
  ),
  tar_target(
    source_maps_focused_files,
    c(source_plot_files, "R/2000_maps_setup.R", "R/2000_maps_focused.R"),
    format = "file"
  ),
  tar_target(
    source_map_update_log_files,
    c(source_plot_files, "R/2000_maps_setup.R", "R/2000_maps_updateLog.R"),
    format = "file"
  ),
  tar_target(
    source_map_animation_files,
    c(source_plot_files, "R/2000_maps_setup.R", "R/2000_maps_animation.R"),
    format = "file"
  ),
  tar_target(
    source_stats_managed_unmanaged_files,
    c(source_plot_files, "R/2000_maps_setup.R", "R/3001_coverageManagedUnmanaged.R",
      "R/forest_mask_counts.R"),
    format = "file"
  ),
  tar_target(
    source_stats_table_summary_files,
    c(source_plot_files, "R/2000_maps_setup.R", "R/3001_theTable.R"),
    format = "file"
  ),
  tar_target(
    source_stats_table_over_time_files,
    c(source_plot_files, "R/2000_maps_setup.R", "R/3001_theTable_v2.R",
      "R/forest_mask_counts.R"),
    format = "file"
  ),
  tar_target(
    source_stats_multitemporal_files,
    c(source_plot_files, "R/2000_maps_setup.R", "R/3003_coverageMultiTemporal.R",
      "R/forest_mask_counts.R"),
    format = "file"
  ),
  tar_target(
    source_stats_acquisition_area_files,
    c(source_core_files, "R/3004_acquisition_area_over_time.R", "R/forest_mask_counts.R"),
    format = "file"
  ),

  # Track website source files separately from generated HTML.
  tar_target(qmd_inputs, qmd_files, format = "file"),

  tar_target(
    bc_status_remote_metadata,
    remote_file_metadata(bc_status_url),
    cue = tar_cue(mode = "always")
  ),
  tar_target(
    bc_status_source_archive,
    download_file_if_changed(
      url = bc_status_url,
      metadata = bc_status_remote_metadata,
      dest_file = bc_status_archive,
      metadata_file = bc_status_metadata_file,
      compare_fields = c("url", "etag", "last_modified", "content_length"),
      adopt_existing = FALSE
    ),
    format = "file"
  ),

  # Online New Brunswick source check. The metadata target reads only HTTP
  # headers; the file target downloads/unzips only when those headers change.
  tar_target(
    nb_lidar_index_remote_metadata,
    remote_file_metadata(nb_lidar_index_url),
    cue = tar_cue(mode = "always")
  ),
  tar_target(
    nb_lidar_index_source_files,
    download_zip_if_changed(
      url = nb_lidar_index_url,
      metadata = nb_lidar_index_remote_metadata,
      dest_dir = nb_lidar_index_dir,
      metadata_file = nb_lidar_index_metadata_file,
      output_files = nb_lidar_index_files,
      shapefile_basenames = nb_lidar_index_basenames
    ),
    format = "file"
  ),
  tar_target(
    on_tile_index_remote_metadata,
    arcgis_item_metadata(on_tile_index_item_url),
    cue = tar_cue(mode = "always")
  ),
  tar_target(
    on_tile_index_source_file,
    download_file_if_changed(
      url = on_tile_index_download_url,
      metadata = on_tile_index_remote_metadata,
      dest_file = on_tile_index_file,
      metadata_file = on_tile_index_metadata_file
    ),
    format = "file"
  ),
  tar_target(
    qc_lidar_index_remote_metadata,
    qc_lidar_index_metadata(qc_lidar_index_resource_url),
    cue = tar_cue(mode = "always")
  ),
  tar_target(
    qc_lidar_index_source_archive,
    download_file_if_changed(
      url = qc_lidar_index_remote_metadata$url,
      metadata = qc_lidar_index_remote_metadata,
      dest_file = qc_lidar_index_archive,
      metadata_file = qc_lidar_index_metadata_file,
      compare_fields = c("url", "etag", "last_modified", "content_length"),
      adopt_existing = FALSE
    ),
    format = "file"
  ),
  tar_target(
    qc_lidar_index_source_file,
    extract_qc_lidar_index(qc_lidar_index_source_archive, qc_lidar_index_file),
    format = "file"
  ),
  tar_target(
    qc_lidar_acquisition_summary,
    summarize_qc_lidar_acquisitions(qc_lidar_index_source_file)
  ),
  tar_target(qc_lidar_legacy_file, qc_lidar_legacy_path, format = "file"),
  tar_target(
    gc_metadata_remote_metadata,
    remote_file_metadata(gc_metadata_url),
    cue = tar_cue(mode = "always")
  ),
  tar_target(
    gc_metadata_source_files,
    download_zip_if_changed(
      url = gc_metadata_url,
      metadata = gc_metadata_remote_metadata,
      dest_dir = gc_metadata_dir,
      metadata_file = gc_metadata_metadata_file,
      output_files = gc_metadata_files
    ),
    format = "file"
  ),

  # Jurisdiction preprocessing. Keeping one target per script allows targets to
  # rerun only the changed jurisdictions instead of invalidating the full stage.
  tar_target(
    preprocess_ab,
    run_scripts_with_env(
      scripts = "R/1001_preprocess_AB.R",
      env = c(SKIP_PROJECT_THEME = "true"),
      output_files = preprocess_output_map$preprocess_ab,
      input_files = c(source_core_files, "R/1001_preprocess_AB.R", ab_frip_source_files)
    ),
    format = "file"
  ),
  tar_target(
    preprocess_bc,
    run_scripts_with_env(
      scripts = "R/1001_preprocess_BC.R",
      env = c(
        SKIP_PROJECT_THEME = "true",
        BC_STATUS_ARCHIVE = bc_status_source_archive
      ),
      output_files = preprocess_output_map$preprocess_bc,
      input_files = c(source_core_files, "R/1001_preprocess_BC.R", bc_status_source_archive)
    ),
    format = "file"
  ),
  tar_target(
    preprocess_nb,
    run_scripts_with_env(
      scripts = "R/1001_preprocess_NB.R",
      env = c(
        SKIP_PROJECT_THEME = "true",
        NB_LIDAR_INDEX_CGVD2013_FILE = nb_lidar_index_source_files[[1]],
        NB_LIDAR_INDEX_CGVD1928_FILE = nb_lidar_index_cgvd1928_file
      ),
      output_files = preprocess_output_map$preprocess_nb,
      input_files = c(
        source_core_files,
        "R/1001_preprocess_NB.R",
        nb_lidar_index_source_files,
        nb_lidar_index_cgvd1928_file
      )
    ),
    format = "file"
  ),
  tar_target(
    preprocess_ns,
    run_scripts_with_env(
      scripts = "R/1001_preprocess_NS.R",
      env = c(SKIP_PROJECT_THEME = "true"),
      output_files = preprocess_output_map$preprocess_ns,
      input_files = c(source_core_files, "R/1001_preprocess_NS.R")
    ),
    format = "file"
  ),
  tar_target(
    on_prf_boundary_files,
    paste0(tools::file_path_sans_ext(on_prf_boundary_path), c(".shp", ".shx", ".dbf", ".prj")),
    format = "file"
  ),
  tar_target(
    preprocess_on,
    run_scripts_with_env(
      scripts = "R/1001_preprocess_ON.R",
      env = c(
        SKIP_PROJECT_THEME = "true",
        ON_TILE_INDEX_FILE = on_tile_index_source_file
      ),
      output_files = preprocess_output_map$preprocess_on,
      input_files = c(
        source_core_files, "R/1001_preprocess_ON.R", on_tile_index_source_file,
        on_prf_boundary_files
      )
    ),
    format = "file"
  ),
  tar_target(
    preprocess_pei,
    run_scripts_with_env(
      scripts = "R/1001_preprocess_PEI.R",
      env = c(SKIP_PROJECT_THEME = "true"),
      output_files = preprocess_output_map$preprocess_pei,
      input_files = c(source_core_files, "R/1001_preprocess_PEI.R")
    ),
    format = "file"
  ),
  tar_target(
    preprocess_qc,
    run_scripts_with_env(
      scripts = "R/1001_preprocess_QC_v2.R",
      env = c(
        SKIP_PROJECT_THEME = "true",
        QC_LIDAR_LEGACY_FILE = qc_lidar_legacy_file,
        QC_LIDAR_INDEX_FILE = qc_lidar_index_source_file
      ),
      output_files = preprocess_output_map$preprocess_qc,
      input_files = c(
        source_core_files, "R/1001_preprocess_QC_v2.R", "R/quebec_lidar.R",
        qc_lidar_legacy_file, qc_lidar_index_source_file
      )
    ),
    format = "file"
  ),
  tar_target(
    preprocess_sk,
    run_scripts_with_env(
      scripts = "R/1001_preprocess_SK.R",
      env = c(SKIP_PROJECT_THEME = "true"),
      output_files = preprocess_output_map$preprocess_sk,
      input_files = c(source_core_files, "R/1001_preprocess_SK.R")
    ),
    format = "file"
  ),
  tar_target(
    preprocess_gc,
    run_scripts_with_env(
      scripts = "R/1001_preprocess_GC.R",
      env = c(
        SKIP_PROJECT_THEME = "true",
        GC_METADATA_GDB_FILE = gc_metadata_source_files[[1]]
      ),
      output_files = preprocess_output_map$preprocess_gc,
      input_files = c(
        source_core_files,
        "R/1001_preprocess_GC.R",
        gc_metadata_source_files,
        preprocess_ab,
        preprocess_bc,
        preprocess_nb,
        preprocess_ns,
        preprocess_on,
        preprocess_pei,
        preprocess_qc,
        preprocess_sk
      )
    ),
    format = "file"
  ),
  tar_target(
    preprocessing,
    c(
      preprocess_ab,
      preprocess_bc,
      preprocess_nb,
      preprocess_ns,
      preprocess_on,
      preprocess_pei,
      preprocess_qc,
      preprocess_sk,
      preprocess_gc
    ),
    format = "file"
  ),

  # National coverage products split into independent no-overlap and
  # overlap-preserving branches so targets can run them in parallel.
  tar_target(
    processing_no_overlaps,
    run_scripts_with_env(
      scripts = processing_no_overlaps_scripts,
      env = c(
        SKIP_PROJECT_THEME = "true",
        COVERAGE_MAIN_FILE = coverage_main_file,
        COVERAGE_CLIPPED_FILE = coverage_clipped_file,
        COVERAGE_GENERALIZED_FILE = coverage_generalized_file
      ),
      output_files = processing_no_overlaps_outputs,
      input_files = c(source_processing_no_overlaps_files, preprocessing)
    ),
    format = "file"
  ),
  tar_target(
    processing_with_overlaps,
    run_scripts_with_env(
      scripts = processing_with_overlaps_scripts,
      env = c(
        SKIP_PROJECT_THEME = "true",
        MULTITEMPORAL_OUTPUT_FILE = multitemporal_output_file,
        OVERLAP_OUTPUT_FILE = overlap_output_file
      ),
      output_files = overlap_working_gpkgs,
      input_files = c(source_processing_with_overlaps_files, preprocessing)
    ),
    format = "file"
  ),

  # Ignore GeoPackage bookkeeping timestamps when deciding whether to publish.
  tar_target(
    main_coverage_fingerprints,
    coverage_fingerprints(processing_no_overlaps[seq_along(main_working_gpkgs)])
  ),
  tar_target(overlap_coverage_fingerprints, coverage_fingerprints(processing_with_overlaps)),
  tar_target(
    main_release,
    publish_coverage(main_working_gpkgs, main_coverage_fingerprints, main_release_templates),
    format = "file"
  ),
  tar_target(
    overlap_release,
    publish_coverage(overlap_working_gpkgs, overlap_coverage_fingerprints, overlap_release_templates),
    format = "file"
  ),

  # Select the previous snapshot only after the current snapshot is known.
  tar_target(
    previous_main_coverage,
    previous_main_coverage_file(main_release[[1]]),
    format = "file"
  ),

  # Maps, animation, and RDS tables/statistics used by the website.
  tar_target(
    maps_main,
    run_scripts_with_env(
      scripts = c("R/2000_maps_setup.R", "R/2000_maps_main.R"),
      env = map_coverage_env(main_release, overlap_release),
      output_files = map_main_outputs,
      input_files = source_maps_main_files
    ),
    format = "file"
  ),
  tar_target(
    maps_focused,
    run_scripts_with_env(
      scripts = c("R/2000_maps_setup.R", "R/2000_maps_focused.R"),
      env = map_coverage_env(main_release, overlap_release),
      output_files = map_focused_outputs,
      input_files = source_maps_focused_files
    ),
    format = "file"
  ),
  tar_target(
    map_update_log,
    if (length(previous_main_coverage)) {
      run_scripts_with_env(
        scripts = c("R/2000_maps_setup.R", "R/2000_maps_updateLog.R"),
        env = c(
          map_coverage_env(main_release),
          UPDATE_LOG_CURRENT_FILE = main_release[[1]],
          UPDATE_LOG_PREVIOUS_FILE = previous_main_coverage
        ),
        output_files = map_update_log_file(main_release[[1]]),
        input_files = source_map_update_log_files
      )
    } else {
      message("No previous main coverage release; skipping the update-log map.")
      character()
    },
    format = "file"
  ),
  tar_target(
    map_animation,
    run_scripts_with_env(
      scripts = c("R/2000_maps_setup.R", "R/2000_maps_animation.R"),
      env = c(
        map_coverage_env(main_release, overlap_release),
        MAP_ANIMATION_FRAME_DIR = map_animation_frame_dir
      ),
      output_files = map_animation_outputs,
      input_files = source_map_animation_files
    ),
    format = "file"
  ),
  tar_target(
    stats_managed_unmanaged,
    run_scripts_with_env(
      scripts = c("R/2000_maps_setup.R", "R/3001_coverageManagedUnmanaged.R"),
      env = map_coverage_env(main_release),
      output_files = managed_unmanaged_outputs,
      input_files = source_stats_managed_unmanaged_files
    ),
    format = "file"
  ),
  tar_target(
    stats_table_summary,
    run_scripts_with_env(
      scripts = c("R/2000_maps_setup.R", "R/3001_theTable.R"),
      env = map_coverage_env(main_release),
      output_files = table_summary_outputs,
      input_files = c(
        source_stats_table_summary_files,
        stats_managed_unmanaged
      )
    ),
    format = "file"
  ),
  tar_target(
    stats_table_over_time,
    run_scripts_with_env(
      scripts = c("R/2000_maps_setup.R", "R/3001_theTable_v2.R"),
      env = map_coverage_env(main_release),
      output_files = table_over_time_outputs,
      input_files = c(
        source_stats_table_over_time_files,
        stats_managed_unmanaged,
        stats_table_summary
      )
    ),
    format = "file"
  ),
  tar_target(
    stats_multitemporal,
    run_scripts_with_env(
      scripts = c("R/2000_maps_setup.R", "R/3003_coverageMultiTemporal.R"),
      env = map_coverage_env(main_release, overlap_release),
      output_files = summary_multitemporal_outputs,
      input_files = c(
        source_stats_multitemporal_files,
        stats_managed_unmanaged
      )
    ),
    format = "file"
  ),
  tar_target(
    stats_acquisition_area_over_time,
    run_scripts_with_env(
      scripts = "R/3004_acquisition_area_over_time.R",
      env = c(
        SKIP_PROJECT_THEME = "true",
        MULTITEMPORAL_OUTPUT_FILE = overlap_release[[1]]
      ),
      output_files = acquisition_area_over_time_outputs,
      input_files = c(
        source_stats_acquisition_area_files,
        stats_managed_unmanaged
      )
    ),
    format = "file"
  ),

  # Render the Quarto website after the image/table targets are current.
  tar_target(
    website,
    {
      invisible(c(
        main_release,
        overlap_release,
        maps_main,
        maps_focused,
        map_update_log,
        map_animation,
        stats_managed_unmanaged,
        stats_table_summary,
        stats_table_over_time,
        stats_multitemporal,
        stats_acquisition_area_over_time
      ))
      purrr::walk(qmd_inputs, ~ suppressMessages(
        quarto::quarto_render(.x, quiet = TRUE)
      ))
      site_outputs
    },
    format = "file"
  )
)
