# =============================================================================
# 00_run_all.R  —  Master replication script
# Run this file to reproduce all outputs from scratch.
#
# Step 1 downloads raw malaria data (~several minutes, internet required).
# Steps 2–5 are reproducible from the saved intermediate files.
#
# Required packages (install once):
#   remotes::install_github("rfsaldanha/microdatasus")
#   install.packages(c("sf","dplyr","tidyr","ggplot2","viridis",
#                      "patchwork","scales","units","readr"))
# =============================================================================

source("01_download_malaria.R")   # Download SIVEP-Malária → data/malaria_raw.rds
source("02_build_panel.R")        # Merge deforestation + malaria → data/panel.rds
source("03_spatial_measure.R")    # Buffer exposure measure → data/buffer_defor.rds
source("04_maps.R")               # Maps → figures/main_maps.{pdf,png}
source("05_descriptives.R")       # Time series & scatter → figures/
