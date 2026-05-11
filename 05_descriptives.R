# =============================================================================
# 05_descriptives.R
# Summary statistics and correlation plots for the 2-page writeup appendix
# =============================================================================

library(dplyr)
library(ggplot2)
library(tidyr)
library(scales)

panel        <- readRDS("data/panel.rds")
buffer_defor <- readRDS("data/buffer_defor.rds")

dir.create("figures", showWarnings = FALSE)

# Amazon municipalities only
amazon_states <- c("ACRE", "AMAPA", "AMAZONAS", "MATO GROSSO",
                   "PARA", "RONDONIA", "RORAIMA", "TOCANTINS", "MARANHAO")
panel_amz <- panel |> filter(state_name %in% amazon_states)

# ---------------------------------------------------------------------------
# Time series: total deforestation and total malaria cases by year
# ---------------------------------------------------------------------------
ts <- panel_amz |>
  group_by(year) |>
  summarise(
    defor_ha      = sum(deforestation_ha, na.rm = TRUE) / 1e6,   # million ha
    malaria_cases = sum(malaria_cases,    na.rm = TRUE) / 1e3     # thousands
  )

ts_long <- ts |>
  pivot_longer(-year, names_to = "series", values_to = "value") |>
  mutate(series = recode(series,
    "defor_ha"      = "Deforestation (million ha)",
    "malaria_cases" = "Malaria cases (thousands)"
  ))

p_ts <- ggplot(ts_long, aes(x = year, y = value, color = series)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  facet_wrap(~ series, scales = "free_y", ncol = 1) +
  scale_color_manual(values = c("#2e7d32", "#c62828"), guide = "none") +
  scale_x_continuous(breaks = seq(2008, 2023, 2)) +
  labs(
    title    = "Deforestation and Malaria — Brazilian Amazon",
    subtitle = "Annual totals across Amazon municipalities",
    x = NULL, y = NULL,
    caption  = "Sources: PRODES/INPE; SIVEP-Malária/DATASUS"
  ) +
  theme_bw(base_size = 11)

ggsave("figures/time_series.pdf", p_ts, width = 8, height = 6)
ggsave("figures/time_series.png", p_ts, width = 8, height = 6, dpi = 300)

# ---------------------------------------------------------------------------
# Scatter: municipality-level deforestation vs malaria (cross-section)
# ---------------------------------------------------------------------------
cross <- panel_amz |>
  group_by(municipality_geocode, state_name) |>
  summarise(
    total_defor_ha = sum(deforestation_ha, na.rm = TRUE),
    total_malaria  = sum(malaria_cases, na.rm = TRUE),
    .groups = "drop"
  ) |>
  filter(total_defor_ha > 0, total_malaria > 0)

p_scatter <- ggplot(cross, aes(x = total_defor_ha, y = total_malaria)) +
  geom_point(alpha = 0.3, color = "#1565c0", size = 1) +
  geom_smooth(method = "lm", color = "#c62828", se = TRUE) +
  scale_x_log10(labels = label_comma()) +
  scale_y_log10(labels = label_comma()) +
  labs(
    title    = "Deforestation vs. Malaria by Municipality",
    subtitle = "Brazilian Amazon municipalities, 2008–2023 totals (log scale)",
    x        = "Cumulative deforestation (ha)",
    y        = "Total malaria cases",
    caption  = "Sources: PRODES/INPE; SIVEP-Malária/DATASUS"
  ) +
  theme_bw(base_size = 11)

ggsave("figures/scatter_defor_malaria.pdf", p_scatter, width = 7, height = 5)
ggsave("figures/scatter_defor_malaria.png", p_scatter, width = 7, height = 5, dpi = 300)

cat("Descriptive figures saved to figures/\n")
