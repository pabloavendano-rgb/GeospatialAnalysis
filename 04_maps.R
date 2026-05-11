# =============================================================================
# 04_maps.R
# Produce publication-quality maps following lecture guidelines:
#   Map 1 — Cumulative deforestation 2008–2023 by municipality (Amazon only)
#   Map 2 — Total malaria cases 2008–2023 by municipality (Amazon only)
#   Map 3 — Buffer deforestation exposure measure (key constructed variable)
#   Map 4 — Bivariate map: deforestation exposure vs malaria incidence
# =============================================================================

library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)
library(viridis)
library(patchwork)
library(scales)

sf_use_s2(FALSE)  # some Brazilian municipality polygons have minor self-intersections

dir.create("figures", showWarnings = FALSE)

# ---------------------------------------------------------------------------
# Load data
# ---------------------------------------------------------------------------
defor  <- st_read("spatial-metrics-brazil-territorial_deforestation_municipality.geojson",
                  quiet = TRUE)
panel       <- readRDS("data/panel.rds")
buffer_defor <- readRDS("data/buffer_defor.rds")

# Aggregate panel to cross-section for mapping
cross_section <- panel |>
  group_by(municipality_geocode, state_name, biome, area_km2) |>
  summarise(
    total_malaria     = sum(malaria_cases, na.rm = TRUE),
    total_defor_ha    = sum(deforestation_ha, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(defor_pct = total_defor_ha / (area_km2 * 100))  # % of muni area

# Add buffer exposure
buffer_totals <- buffer_defor |>
  mutate(buffer_total_ha = rowSums(across(starts_with("buffer_defor_ha_")))) |>
  select(focal_geocode, buffer_total_ha)

cross_section <- cross_section |>
  left_join(buffer_totals, by = c("municipality_geocode" = "focal_geocode"))

# Merge geometry
map_df <- defor |>
  select(municipality_geocode) |>
  left_join(cross_section, by = "municipality_geocode")

# Amazon states subset (Legal Amazônia)
amazon_states <- c("ACRE", "AMAPA", "AMAZONAS", "MATO GROSSO",
                   "PARA", "RONDONIA", "RORAIMA", "TOCANTINS", "MARANHAO")
map_amazon <- map_df |> filter(state_name %in% amazon_states)

# ---------------------------------------------------------------------------
# Theme for all maps
# ---------------------------------------------------------------------------
theme_map <- function() {
  theme_void(base_size = 11) +
    theme(
      plot.title    = element_text(face = "bold", size = 12, hjust = 0.5),
      plot.subtitle = element_text(size = 9, hjust = 0.5, color = "grey40"),
      legend.position  = "bottom",
      legend.key.width = unit(1.5, "cm"),
      legend.title     = element_text(size = 8),
      legend.text      = element_text(size = 7),
      plot.margin      = margin(5, 5, 5, 5)
    )
}

# ---------------------------------------------------------------------------
# Map 1: Cumulative deforestation
# ---------------------------------------------------------------------------
p1 <- ggplot(map_amazon) +
  geom_sf(aes(fill = total_defor_ha / 1000), color = NA) +
  scale_fill_viridis_c(
    option    = "inferno",
    name      = "Thousand ha",
    na.value  = "grey80",
    trans     = "log1p",
    labels    = label_comma()
  ) +
  labs(
    title    = "Cumulative Deforestation",
    subtitle = "Brazilian Amazon, 2008–2023"
  ) +
  theme_map()

# ---------------------------------------------------------------------------
# Map 2: Total malaria cases
# ---------------------------------------------------------------------------
p2 <- ggplot(map_amazon) +
  geom_sf(aes(fill = total_malaria), color = NA) +
  scale_fill_viridis_c(
    option   = "plasma",
    name     = "Cases",
    na.value = "grey80",
    trans    = "log1p",
    labels   = label_comma()
  ) +
  labs(
    title    = "Total Malaria Cases",
    subtitle = "Brazilian Amazon, 2008–2023"
  ) +
  theme_map()

# ---------------------------------------------------------------------------
# Map 3: Buffer deforestation exposure (key measure)
# ---------------------------------------------------------------------------
p3 <- ggplot(map_amazon) +
  geom_sf(aes(fill = buffer_total_ha / 1000), color = NA) +
  scale_fill_viridis_c(
    option   = "mako",
    name     = "Thousand ha\n(50 km buffer)",
    na.value = "grey80",
    trans    = "log1p",
    labels   = label_comma()
  ) +
  labs(
    title    = "Deforestation Exposure (50 km Buffer)",
    subtitle = "Spatial spillover measure — Brazilian Amazon"
  ) +
  theme_map()

# ---------------------------------------------------------------------------
# Map 4: Bivariate map — deforestation exposure vs malaria
# Classify each dimension into 3 quantile bins → 3×3 = 9 classes
# ---------------------------------------------------------------------------
bivar_df <- map_amazon |>
  mutate(
    q_defor  = ntile(buffer_total_ha, 3),
    q_malaria = ntile(total_malaria, 3),
    bivar_class = paste0(q_defor, "-", q_malaria)
  )

# 3×3 colour scheme (blue=deforestation, red=malaria, purple=both high)
bivar_colors <- c(
  "1-1" = "#e8e8e8", "2-1" = "#ace4e4", "3-1" = "#5ac8c8",
  "1-2" = "#dfb0d6", "2-2" = "#a5b3cc", "3-2" = "#5a90b3",
  "1-3" = "#be64ac", "2-3" = "#8c62aa", "3-3" = "#3b4994"
)

p4 <- ggplot(bivar_df) +
  geom_sf(aes(fill = bivar_class), color = NA) +
  scale_fill_manual(values = bivar_colors, na.value = "grey80", guide = "none") +
  labs(
    title    = "Deforestation Exposure × Malaria (Bivariate)",
    subtitle = "Blue = high deforestation | Red = high malaria | Purple = both"
  ) +
  theme_map()

# ---------------------------------------------------------------------------
# Combine and save
# ---------------------------------------------------------------------------
combined <- (p1 | p2) / (p3 | p4) +
  plot_annotation(
    title   = "Deforestation and Malaria in the Brazilian Amazon",
    caption = "Sources: PRODES/INPE (deforestation); SIVEP-Malária/DATASUS (malaria cases)",
    theme   = theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5))
  )

ggsave("figures/main_maps.pdf", combined, width = 14, height = 10)
ggsave("figures/main_maps.png", combined, width = 14, height = 10, dpi = 300)
cat("Maps saved to figures/\n")

# ---------------------------------------------------------------------------
# Export spatial layers for QGIS
# ---------------------------------------------------------------------------
dir.create("data/qgis", showWarnings = FALSE, recursive = TRUE)

# Amazon municipalities with all analysis variables attached
st_write(map_amazon, "data/qgis/amazon_analysis.geojson",
         delete_dsn = TRUE, quiet = TRUE)

# Full Brazil for basemap/context
st_write(map_df, "data/qgis/brazil_full.geojson",
         delete_dsn = TRUE, quiet = TRUE)

cat("QGIS layers saved to data/qgis/\n")
