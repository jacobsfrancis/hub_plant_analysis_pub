# R/03_compute_predictors.R
#
# Purpose: Compute all park-level predictors and response variables.
#
# Inputs  (must already exist):
#   data_derived/cleaned_data.rds        – sf object (poly_id, group, scientific_name, geometry)
#   data_derived/global_plant_degree.csv – (plant, degree)
#   data_derived/hub_plants.csv          – (plant, rank)  — hub set, top 5
#
# Outputs:
#   data_derived/park_covariates.csv     – one row per park; response + covariates
#   data_derived/park_plants_presence.csv– (poly_id, plant) angiosperm presence per park
#
# Predictor definitions
#   hub_count        = number of hub plants (top-5 set) present in park
#   top_5_mean_degree= mean global degree of the top-5 degree plants present in park
#                      (if <5 plants with degree data, use mean of available; n_used recorded)
# ─────────────────────────────────────────────────────────────────────────────

suppressPackageStartupMessages({
  library(here)
  library(tidyverse)
  library(sf)
})

source(here("R", "utils.R"))

rule("03 — Compute park-level predictors")

# ── Load inputs ──────────────────────────────────────────────────────────────
cleaned_data      <- read_rds(here("data_derived", "cleaned_data.rds"))
global_plant_deg  <- read_csv(here("data_derived", "global_plant_degree.csv"), show_col_types = FALSE)
hub_plants_df     <- read_csv(here("data_derived", "hub_plants.csv"),          show_col_types = FALSE)
hub_plants        <- hub_plants_df$plant

cat("Hub plants (top 5):\n")
print(hub_plants)

# ── 1. Park-level response and effort ────────────────────────────────────────
park_covars <- cleaned_data %>%
  st_drop_geometry() %>%
  ungroup() %>%
  mutate(poly_id = as.character(poly_id)) %>%
  group_by(poly_id, group) %>%
  summarise(
    n_taxa = n_distinct(scientific_name),
    n_obs  = n(),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from  = group,
    values_from = c(n_taxa, n_obs),
    values_fill = 0
  ) %>%
  rename(
    pollinator_richness = n_taxa_Pollinators,
    pollinator_obs      = n_obs_Pollinators,
    angiosperm_richness = n_taxa_Angiosperms,
    angiosperm_obs      = n_obs_Angiosperms
  ) %>%
  mutate(
    log_poll_effort  = log(pollinator_obs),
    log_angio_effort = log(angiosperm_obs)
  )

stopifnot(anyDuplicated(park_covars$poly_id) == 0)
rule("Park-level summaries")
cat("Parks total: ", fmt_int(nrow(park_covars)), "\n", sep = "")
cat("Pollinator richness: ", fmt_int(min(park_covars$pollinator_richness)),
    "–", fmt_int(max(park_covars$pollinator_richness)), "\n", sep = "")

# ── 2. Angiosperm presence per park ──────────────────────────────────────────
plants_by_park <- cleaned_data %>%
  st_drop_geometry() %>%
  ungroup() %>%
  filter(group == "Angiosperms") %>%
  mutate(poly_id = as.character(poly_id)) %>%
  distinct(poly_id, scientific_name) %>%
  rename(plant = scientific_name)

cat("Unique park–plant combinations: ", fmt_int(nrow(plants_by_park)), "\n", sep = "")

# Name-match diagnostic
frac_match <- mean(plants_by_park$plant %in% global_plant_deg$plant)
cat("Fraction of iNat angiosperm names found in curated network: ",
    fmt_num(frac_match, 3), "\n", sep = "")

# ── 3. hub_count per park ─────────────────────────────────────────────────────
park_hub_count <- plants_by_park %>%
  group_by(poly_id) %>%
  summarise(
    hub_count = sum(plant %in% hub_plants),
    .groups   = "drop"
  )

# ── 4. top_5_mean_degree per park ────────────────────────────────────────────
# Join plant presence to global degree, then take top-5 degrees per park
park_top5_mean_degree <- plants_by_park %>%
  left_join(global_plant_deg, by = "plant") %>%
  filter(!is.na(degree)) %>%               # only plants with degree data
  group_by(poly_id) %>%
  arrange(desc(degree), .by_group = TRUE) %>%
  slice_head(n = 5) %>%                    # top 5 by degree within each park
  summarise(
    top_5_mean_degree = mean(degree),
    n_plants_used     = n(),               # record how many were available (may be <5)
    .groups           = "drop"
  )

cat("Parks with at least 1 plant degree match: ",
    fmt_int(n_distinct(park_top5_mean_degree$poly_id)), "\n", sep = "")

parks_lt5 <- sum(park_top5_mean_degree$n_plants_used < 5)
if (parks_lt5 > 0) {
  cat("  WARNING: ", parks_lt5, " park(s) had <5 plants with degree data (mean of available used).\n", sep = "")
}

# ── 5. Merge all predictors ───────────────────────────────────────────────────
park_covars_full <- park_covars %>%
  left_join(park_hub_count,        by = "poly_id") %>%
  left_join(park_top5_mean_degree, by = "poly_id") %>%
  mutate(hub_count = replace_na(hub_count, 0L))

rule("Final predictor summary (all parks)")
cat("Parks: ", fmt_int(nrow(park_covars_full)), "\n", sep = "")
cat("hub_count range:         ", min(park_covars_full$hub_count, na.rm = TRUE),
    "–", max(park_covars_full$hub_count, na.rm = TRUE), "\n", sep = "")
cat("top_5_mean_degree range: ",
    fmt_num(min(park_covars_full$top_5_mean_degree, na.rm = TRUE)),
    "–",
    fmt_num(max(park_covars_full$top_5_mean_degree, na.rm = TRUE)), "\n", sep = "")

# ── 6. Save outputs ──────────────────────────────────────────────────────────
write_csv(park_covars_full, here("data_derived", "park_covariates.csv"))
write_csv(plants_by_park,   here("data_derived", "park_plants_presence.csv"))

cat("\nSaved: data_derived/park_covariates.csv\n")
cat("Saved: data_derived/park_plants_presence.csv\n")

invisible(list(
  park_covars_full = park_covars_full,
  plants_by_park   = plants_by_park,
  hub_plants       = hub_plants,
  global_plant_deg = global_plant_deg
))
