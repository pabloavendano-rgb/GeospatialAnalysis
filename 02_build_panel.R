# =============================================================================
# 02_build_panel.R
# Aggregate malaria cases to municipality × year panel and merge with
# deforestation data. Constructs the spatial measure used for analysis.
# =============================================================================

library(sf)
library(dplyr)
library(tidyr)
library(readr)

sf_use_s2(FALSE)  # some Brazilian municipality polygons have minor self-intersections

# ---------------------------------------------------------------------------
# 1. Load deforestation shapefile
# ---------------------------------------------------------------------------
defor <- st_read("spatial-metrics-brazil-territorial_deforestation_municipality.geojson",
                 quiet = TRUE)

# Add municipality area in km² (used to normalise deforestation intensity)
defor <- defor |>
  mutate(area_km2 = as.numeric(st_area(geometry)) / 1e6)

# Pivot to long format: one row per municipality × year
defor_long <- defor |>
  st_drop_geometry() |>
  select(municipality_geocode, municipality_name, state_name, biome, area_km2,
         starts_with("deforestation_hectares_")) |>
  pivot_longer(
    cols      = starts_with("deforestation_hectares_"),
    names_to  = "year",
    values_to = "deforestation_ha"
  ) |>
  mutate(year = as.integer(sub("deforestation_hectares_", "", year)))

# Deforestation intensity: share of municipality area deforested in that year
defor_long <- defor_long |>
  mutate(defor_intensity = deforestation_ha / (area_km2 * 100))  # ha → % of km²

# Cumulative deforestation up to each year (within the 2008–2024 window)
defor_long <- defor_long |>
  arrange(municipality_geocode, year) |>
  group_by(municipality_geocode) |>
  mutate(cumul_defor_ha = cumsum(deforestation_ha)) |>
  ungroup()

# ---------------------------------------------------------------------------
# 2. Load and aggregate malaria cases
# ---------------------------------------------------------------------------
# Expected columns in SIVEP-Malária: ID_MUNICIP (7-digit code), DT_NOTIF (date)
malaria_raw <- readRDS("data/malaria_raw.rds")

malaria_annual <- malaria_raw |>
  mutate(
    muni_code = as.character(ID_MUNICIP),
    year      = as.integer(format(as.Date(DT_NOTIFIC, "%Y-%m-%d"), "%Y"))
  ) |>
  filter(!is.na(muni_code), !is.na(year), year >= 2008, year <= 2023) |>
  group_by(muni_code, year) |>
  summarise(malaria_cases = n(), .groups = "drop")

# ---------------------------------------------------------------------------
# 3. Merge deforestation + malaria
# ---------------------------------------------------------------------------
# SIVEP uses 7-digit codes; our geocode is also 7 digits
# SINAN uses 6-digit codes; deforestation data uses 7-digit IBGE codes.
# Drop the check digit (last character) from the 7-digit code to match SINAN.
panel <- defor_long |>
  filter(year <= 2023) |>
  mutate(muni_code_6 = substr(municipality_geocode, 1, 6)) |>
  left_join(
    malaria_annual,
    by = c("muni_code_6" = "muni_code", "year")
  ) |>
  select(-muni_code_6) |>
  mutate(malaria_cases = replace_na(malaria_cases, 0))

# Population-normalised incidence requires population data (see note below)
# For now use raw case counts; assignment 3 can add IBGE population estimates

saveRDS(panel, "data/panel.rds")
cat("Panel saved:", nrow(panel), "municipality-year observations\n")
cat("Years:", min(panel$year), "to", max(panel$year), "\n")
cat("Municipalities:", n_distinct(panel$municipality_geocode), "\n")
