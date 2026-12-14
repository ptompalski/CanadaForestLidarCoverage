#preprocess QC acquision

if (!exists("the_crs") || !exists("coverage_output_paths")) {
  source("R/0000_setup.R")
}
if (!exists("qc_lidar_latest_dates")) {
  source("R/quebec_lidar.R", local = TRUE)
}

# https://www.donneesquebec.ca/recherche/dataset/donnees-lidar-du-quebec
qc_legacy_file <- Sys.getenv("QC_LIDAR_LEGACY_FILE", unset = "layers/source_layers/QC/INDEX_LiDAR.gpkg")
qc_current_file <- Sys.getenv("QC_LIDAR_INDEX_FILE", unset = "layers/source_layers/QC/Index_lidar_current.gpkg")
qc_output_paths <- coverage_output_paths("QC")

qc_legacy <- read_sf(
  qc_legacy_file,
  query = paste(
    "SELECT geom, UUID, NOM_DOCU, PROJET, ANNEE_FIN AS YEAR, DENSITE_POINT_M2 AS PPM",
    "FROM Index_Tuiles_LiDAR WHERE DENSITE_POINT_M2 <> 999"
  )
) %>%
  filter(!st_is_empty(st_geometry(.)))
qc_legacy_keys <- qc_legacy %>%
  st_drop_geometry() %>%
  select(UUID, NOM_DOCU, PROJET, YEAR)

# Keep legacy point-density values when the current index lists the same tile.
qc_current <- read_sf(
  qc_current_file,
  query = "SELECT geom, UUID, NOM_TUILE, PROJET, DATES_ACQUISITION, DENSITE FROM Index_Tuiles_LiDAR"
) %>%
  anti_join(qc_legacy_keys, by = "UUID", na_matches = "never") %>%
  mutate(YEAR = as.integer(substr(qc_lidar_latest_dates(DATES_ACQUISITION), 1, 4))) %>%
  anti_join(
    qc_legacy_keys,
    by = c("NOM_TUILE" = "NOM_DOCU", "PROJET", "YEAR"),
    na_matches = "never"
  ) %>%
  mutate(PPM = readr::parse_double(sub(" impulsions?/m2$", "", DENSITE), na = c("", "Inc")))

ALS_QC <- bind_rows(
  qc_legacy %>% select(YEAR, PPM) %>% st_transform(crs = the_crs),
  qc_current %>% select(YEAR, PPM) %>% st_transform(crs = the_crs)
)
st_geometry(ALS_QC) <- "geometry"
ALS_QC <- ALS_QC %>%
  filter(!st_is_empty(geometry)) %>%
  st_make_valid()

# Safe group-wise union
ALS_QC <- ALS_QC %>%
  group_by(YEAR, PPM) %>%
  summarise(
    geometry = st_union((geometry)),
    .groups = "drop"
  ) %>%
  st_make_valid()


ALS_QC <- ALS_QC %>%
  # st_make_valid() %>%
  # st_as_sf() %>%
  assign_province_by_location() %>%
  group_by(Province, YEAR, PPM) %>%
  summarise(geometry = st_union(geometry), .groups = "drop") %>%
  mutate(area = units::set_units(as.numeric(st_area(geometry)), m^2)) %>%
  mutate(isAvailable = 1) %>%
  add_source_metadata("QC donneesquebec.ca", "Open point cloud and derivatives") %>%
  relocate(Province, YEAR, PPM, area, isAvailable, source_provider, source_access)

#save
st_write(
  ALS_QC,
  dsn = qc_output_paths$file,
  append = F
)


#version without overlaps
ALS_QC_diss <- remove_overlaps_by_attr(ALS_QC, "YEAR")
ALS_QC_diss <- ALS_QC_diss %>%
  mutate(area = units::set_units(as.numeric(st_area(geometry)), m^2))

st_write(
  ALS_QC_diss,
  dsn = qc_output_paths$diss_file,
  append = F
)

# P$YEAR <- P$ANNEE_FIN

# P <- P %>%
#   st_as_sf() %>%
#   filter(!is.na(ANNEE_FIN)) %>%
#   filter(!st_is_empty(geom))

# P <- P %>% mutate(.id = row_number())

# # ---------------------- BUILD CANDIDATE PAIRS --------------------------------
# # Use sparse index of true overlaps (excludes boundary-only touches)
# ov_idx <- st_overlaps(P, sparse = TRUE)

# # Convert to a tidy pairs table (id_a < id_b to avoid duplicates)
# pairs_tbl <- tibble(
#   id_a = seq_along(ov_idx),
#   id_b_list = ov_idx
# ) %>%
#   unnest_longer(id_b_list, values_to = "id_b") %>%
#   filter(id_a < id_b)

# overlaps <- pmap_dfr(
#   list(pairs_tbl$id_a, pairs_tbl$id_b),
#   function(a, b) {
#     A <- P[P$.id == a, ]
#     B <- P[P$.id == b, ]
#     I <- suppressWarnings(st_intersection(A, B))
#     if (nrow(I) == 0 || any(st_is_empty(I))) {
#       return(NULL)
#     }

#     # Keep attributes from both polygons
#     I %>%
#       mutate(
#         id_a = a,
#         id_b = b,
#         YEAR_a = A$YEAR[[1]],
#         YEAR_b = B$YEAR[[1]]
#       )
#   }
# )

# # Drop empty just in case, compute areas & tidy attributes

# overlaps <- overlaps %>%
#   filter(!st_is_empty(geom)) %>%
#   mutate(
#     overlap_area_m2 = set_units(st_area(geom), m^2),
#     overlap_area_km2 = set_units(overlap_area_m2, km^2),
#     older_year = pmin(YEAR_a, YEAR_b, na.rm = TRUE),
#     newer_year = pmax(YEAR_a, YEAR_b, na.rm = TRUE),
#     delta_year = newer_year - older_year
#   ) %>%
#   # Reorder & keep just what’s useful; keep geometry
#   select(
#     id_a,
#     id_b,
#     YEAR_a,
#     YEAR_b,
#     older_year,
#     newer_year,
#     delta_year,
#     overlap_area_m2,
#     overlap_area_km2,
#     geom
#   ) %>%
#   # Optional: dissolve multipart intersections that may arise
#   st_make_valid()

# st_write(overlaps, "layers/pre-processed/QC/QC_overlaps.gpkg")

# plot(overlaps["delta_year"])
