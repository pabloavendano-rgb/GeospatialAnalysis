# =============================================================================
# 01_download_malaria.R
# Download malaria case data from DATASUS (SIVEP-Malária) by municipality
# Source: https://datasus.saude.gov.br/transferencia-de-arquivos/
# Package: microdatasus — wraps DATASUS FTP transfers
# =============================================================================

# install.packages("remotes")
# remotes::install_github("rfsaldanha/microdatasus")

library(microdatasus)
library(dplyr)
library(readr)

# SIVEP-Malária files span 2003–present; we align with deforestation data: 2008–2023
# Each year download can take a few minutes depending on connection speed
years <- 2008:2023

malaria_list <- lapply(years, function(yr) {
  cat("Downloading SIVEP-Malária", yr, "...\n")
  tryCatch({
    df <- fetch_datasus(
      year_start  = yr,
      year_end    = yr,
      information_system = "SINAN-MALARIA"
    )
    df$year <- yr
    df
  }, error = function(e) {
    message("Failed for year ", yr, ": ", e$message)
    NULL
  })
})

malaria_raw <- bind_rows(Filter(Negate(is.null), malaria_list))

# Save raw download to avoid re-downloading
dir.create("data", showWarnings = FALSE)
saveRDS(malaria_raw, "data/malaria_raw.rds")
cat("Saved", nrow(malaria_raw), "malaria records to data/malaria_raw.rds\n")
