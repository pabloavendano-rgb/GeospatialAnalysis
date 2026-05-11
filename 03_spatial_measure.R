# =============================================================================
# 03_spatial_measure.R
# Construct the KEY spatial measure:
#   "Deforestation exposure" — cumulative deforestation within a 50 km buffer
#   around each municipality centroid, normalized by buffer area.
#
# This captures SPILLOVER effects: municipalities near heavy deforestation
# face elevated malaria risk even if their own territory wasn't cleared
# (Anopheles mosquitoes disperse; settlers move; disease doesn't respect
#  administrative boundaries).
# =============================================================================

library(sf)
library(dplyr)
library(units)

sf_use_s2(FALSE)  # some Brazilian municipality polygons have minor self-intersections

# ---------------------------------------------------------------------------
# 1. Compute municipality centroids & project to metric CRS
# ---------------------------------------------------------------------------
defor <- st_read("spatial-metrics-brazil-territorial_deforestation_municipality.geojson",
                 quiet = TRUE)

# SIRGAS 2000 / Brazil Polyconic — good for area/distance across Brazil
defor_proj <- st_transform(defor, crs = 5880)
defor_proj <- st_make_valid(defor_proj)

centroids <- st_centroid(defor_proj) |>
  select(municipality_geocode)

# ---------------------------------------------------------------------------
# 2. Build 50 km buffers around centroids
# ---------------------------------------------------------------------------
buffers <- st_buffer(centroids, dist = set_units(50, "km")) |>
  rename(focal_geocode = municipality_geocode)

# ---------------------------------------------------------------------------
# 3. Spatial join: which municipalities fall (partially) inside each buffer?
# ---------------------------------------------------------------------------
# st_intersection gives the overlapping polygon fragment → exact area
cat("Running spatial intersection (this takes ~5 min)...\n")
intersection <- st_intersection(
  defor_proj |> select(municipality_geocode, starts_with("deforestation_hectares_")),
  buffers
) |>
  mutate(overlap_area_km2 = as.numeric(st_area(geometry)) / 1e6)

# ---------------------------------------------------------------------------
# 4. Weight deforestation by overlap area share
# ---------------------------------------------------------------------------
intersection_df <- intersection |>
  st_drop_geometry() |>
  group_by(focal_geocode) |>
  mutate(total_overlap_km2 = sum(overlap_area_km2),
         weight = overlap_area_km2 / total_overlap_km2) |>
  ungroup()

# Weighted sum of annual deforestation within the buffer
buffer_defor <- intersection_df |>
  mutate(across(starts_with("deforestation_hectares_"),
                ~ .x * weight,
                .names = "weighted_{.col}")) |>
  group_by(focal_geocode) |>
  summarise(across(starts_with("weighted_deforestation_hectares_"), sum),
            .groups = "drop") |>
  rename_with(~ sub("weighted_deforestation_hectares_", "buffer_defor_ha_", .x),
              starts_with("weighted_deforestation_hectares_"))

saveRDS(buffer_defor, "data/buffer_defor.rds")
cat("Saved buffer deforestation exposure measure.\n")
cat("Municipalities processed:", nrow(buffer_defor), "\n")
