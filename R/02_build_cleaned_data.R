# R/02_build_cleaned_data.R
#
# Purpose: Validate the cached cleaned_data.rds and document its provenance.
#
# The cleaned_data.rds file is an sf object built from the county-wide iNaturalist
# API pull (10 July 2024). It contains Research Grade observations spatially filtered
# to Broward County urban parks (shapefile from Miguez et al. 2025), retaining only
# parks with sufficient combined pollinator + angiosperm observations (final N = 39 parks).
#
# Required columns:
#   poly_id         – integer park identifier
#   group           – "Pollinators" | "Angiosperms"
#   scientific_name – species name (character)
#   geometry        – sf point geometry
#
# To rebuild from scratch:
#   1. Download iNaturalist observations via the iNaturalist API for Broward County
#      (Apoidea, Bombyliidae, Cetoniinae, Lepidoptera, Lepturinae + all Angiosperms)
#   2. Spatially filter to park polygons (parks_polygons.gpkg)
#   3. Retain parks meeting the minimum-observation threshold
#   4. Save as data_derived/cleaned_data.rds using sf::write_rds()
#
# This script simply verifies the cached file and prints a summary.
# ─────────────────────────────────────────────────────────────────────────────

suppressPackageStartupMessages({
  library(here)
  library(tidyverse)
  library(sf)
})

source(here("R", "utils.R"))

rule("02 — Validate cleaned_data.rds")

path_cleaned <- here("data_derived", "cleaned_data.rds")

if (!file.exists(path_cleaned)) {
  stop(
    "cleaned_data.rds not found at ", path_cleaned, "\n",
    "See script comments for rebuild instructions."
  )
}

cleaned_data <- read_rds(path_cleaned)

# ---- Validate required columns ----
required_cols <- c("poly_id", "group", "scientific_name")
missing_cols  <- setdiff(required_cols, names(cleaned_data))
if (length(missing_cols) > 0) {
  stop("cleaned_data.rds is missing required columns: ", paste(missing_cols, collapse = ", "))
}
if (!inherits(cleaned_data, "sf")) {
  warning("cleaned_data.rds is not an sf object — geometry column may be absent.")
}

# ---- Summary ----
rule("Dataset summary")
cat("Total rows:    ", fmt_int(nrow(cleaned_data)), "\n", sep = "")
cat("Parks (poly_id):", fmt_int(n_distinct(cleaned_data$poly_id)), "\n", sep = "")
cat("\nObservations by group:\n")
cleaned_data %>%
  st_drop_geometry() %>%
  count(group) %>%
  print()

cat("\nFile validated successfully.\n")

invisible(cleaned_data)
