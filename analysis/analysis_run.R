# analysis/analysis_run.R
#
# End-to-end reproducible pipeline for:
#   "Hub plants predict pollinator richness across Broward County parks"
#
# Run this single script to reproduce all derived data, model results,
# tables, and figures from the raw data files.
#
# Usage (from project root or RStudio):
#   source("analysis/analysis_run.R")
#   OR: Rscript analysis/analysis_run.R
#
# Prerequisites:
#   1. `here` package installed  (install.packages("here"))
#   2. All other packages listed below installed
#   3. data_raw/interactions_data_4_4_2025.csv  present
#   4. data_derived/cleaned_data.rds            present
#
# Optional: use renv for exact package versions
#   renv::restore()   # if renv.lock is present
# ─────────────────────────────────────────────────────────────────────────────

# ---- 0. Bootstrap: ensure `here` is available ----
if (!requireNamespace("here", quietly = TRUE)) {
  stop("Please install the `here` package first:\n  install.packages(\"here\")")
}
library(here)

cat("Project root: ", here(), "\n", sep = "")

# ---- 0b. Required packages ----
required_pkgs <- c(
  "tidyverse", "lubridate", "sf",
  "igraph", "ggraph",
  "MASS", "DHARMa", "car", "broom",
  "ggplot2", "patchwork",
  "here"
)
missing_pkgs <- required_pkgs[!sapply(required_pkgs, requireNamespace, quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop(
    "Missing packages: ", paste(missing_pkgs, collapse = ", "),
    "\nInstall with: install.packages(c(\"", paste(missing_pkgs, collapse = '", "'), "\"))"
  )
}

# Helper: source a script into a dedicated environment, return that environment
source_into <- function(script_path) {
  e <- new.env(parent = globalenv())
  source(script_path, local = e)
  e
}

# ── STEP 1: Build global network + define hub set ──────────────────────────
cat("\n=== STEP 1: Build global network ===\n")
e1 <- source_into(here("R","01_build_global_network.R"))
interactions_clean <- e1$interactions_clean
plant_roles        <- e1$plant_roles
hub_plants         <- e1$hub_plants
g                  <- e1$g

# ── STEP 2: Validate cleaned_data.rds ──────────────────────────────────────
cat("\n=== STEP 2: Validate cleaned data ===\n")
source_into(here("R", "02_build_cleaned_data.R"))

# ── STEP 3: Compute park-level predictors ──────────────────────────────────
cat("\n=== STEP 3: Compute predictors ===\n")
source_into(here("R", "03_compute_predictors.R"))
# outputs written to data_derived/; step 4 reads CSVs fresh

# ── STEP 4: Fit models + permutation test ──────────────────────────────────
cat("\n=== STEP 4: Fit models + permutation test ===\n")
e4 <- source_into(here("R", "04_fit_models.R"))
env2         <- e4$env2
env2_sec     <- e4$env2_sec
m_primary    <- e4$m_primary
m_secondary  <- e4$m_secondary
sens_results <- e4$sens_results
lr_perm      <- e4$lr_perm
lr_obs       <- e4$lr_obs
p_emp        <- e4$p_emp

# ── STEP 5: Make figures ───────────────────────────────────────────────────
cat("\n=== STEP 5: Make figures ===\n")
# 05 needs objects from steps 1 + 4 in scope
source(here("R", "05_make_figures.R"), local = TRUE)

# ═══════════════════════════════════════════════════════════════════════════
cat("\n\n========================================\n")
cat("ANALYSIS COMPLETE\n")
cat("========================================\n\n")
cat("Tables  → outputs/tables/\n")
cat("Figures → outputs/figures/\n")
cat("\nKey results:\n")
cat("  Hub plants (top 5):   ", paste(hub_plants, collapse = ", "), "\n", sep = "")
cat("  Parks in main model:  ", nrow(env2), "\n", sep = "")
cat("  Permutation p-value:  ", signif(p_emp, 3), "\n", sep = "")
cat("\nSession info:\n")
print(sessionInfo())
