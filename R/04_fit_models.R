# R/04_fit_models.R
#
# Purpose: Fit all statistical models, run the permutation test and sensitivity
#          analysis, and write manuscript tables.
#
# Inputs:
#   data_derived/park_covariates.csv
#   data_derived/park_plants_presence.csv
#   data_derived/global_plant_degree.csv
#   data_derived/hub_plants.csv
#
# Outputs:
#   outputs/tables/Table1_main_model.csv   – primary NB model coefficients + Type II tests
#   outputs/tables/TableS1_robustness.csv  – secondary model + sensitivity
#
# Models:
#   PRIMARY:   pollinator_richness ~ hub_count + I(hub_count^2) +
#                                    log_poll_effort + angiosperm_richness  [NB]
#   SECONDARY: same structure but predictor = top_5_mean_degree              [NB]
#   PERMUTATION TEST: set-randomization; B = 5000
#   SENSITIVITY:      vary hub-set size K = 3:10
# ─────────────────────────────────────────────────────────────────────────────

suppressPackageStartupMessages({
  library(here)
  library(MASS)      # glm.nb
  library(tidyverse)
  library(emmeans)
  library(DHARMa)    # residual diagnostics
  library(car)       # Anova()
  library(broom)     # tidy()
})

source(here("R", "utils.R"))

set.seed(42)

# ── Load inputs ───────────────────────────────────────────────────────────────
park_cov         <- read_csv(here("data_derived", "park_covariates.csv"),      show_col_types = FALSE)
plants_by_park   <- read_csv(here("data_derived", "park_plants_presence.csv"), show_col_types = FALSE)
global_plant_deg <- read_csv(here("data_derived", "global_plant_degree.csv"),  show_col_types = FALSE)
hub_plants_df    <- read_csv(here("data_derived", "hub_plants.csv"),           show_col_types = FALSE)
hub_plants       <- hub_plants_df$plant

# ── Analysis dataset ──────────────────────────────────────────────────────────
env2 <- park_cov %>%
  mutate(poly_id = as.character(poly_id)) %>%
  drop_na(hub_count, pollinator_richness, log_poll_effort, angiosperm_richness)

rule("Model dataset (env2)")
cat("Parks used: ", fmt_int(nrow(env2)), "\n", sep = "")
cat("hub_count range:         ", min(env2$hub_count), "–", max(env2$hub_count), "\n", sep = "")
cat("pollinator_richness range:", min(env2$pollinator_richness), "–", max(env2$pollinator_richness), "\n", sep = "")

# helper to make results table ####
build_nb_results_table <- function(model, model_label = NULL) {
  
  # coefficient table from model summary
  coef_mat <- coef(summary(model))
  coef_tbl <- as.data.frame(coef_mat) %>%
    tibble::rownames_to_column("term") %>%
    as_tibble()
  
  est_col <- names(coef_tbl)[grepl("^Estimate$", names(coef_tbl))]
  se_col  <- names(coef_tbl)[grepl("Std\\. ?Error", names(coef_tbl))]
  
  if (length(est_col) == 0 || length(se_col) == 0) {
    stop(
      "Could not identify estimate / SE columns in coefficient summary.\n",
      "Columns found were: ", paste(names(coef_tbl), collapse = ", ")
    )
  }
  
  coef_tbl <- coef_tbl %>%
    transmute(
      term      = term,
      estimate  = as.numeric(.data[[est_col[1]]]),
      std.error = as.numeric(.data[[se_col[1]]])
    ) %>%
    filter(term != "(Intercept)")
  
  # confidence intervals
  ci_mat <- confint(model)
  ci_tbl <- as.data.frame(ci_mat, stringsAsFactors = FALSE) %>%
    tibble::rownames_to_column("term") %>%
    as_tibble()
  
  ci_col_lo <- names(ci_tbl)[2]
  ci_col_hi <- names(ci_tbl)[3]
  
  ci_tbl <- ci_tbl %>%
    transmute(
      term      = term,
      conf.low  = as.numeric(.data[[ci_col_lo]]),
      conf.high = as.numeric(.data[[ci_col_hi]])
    ) %>%
    filter(term != "(Intercept)")
  
  # Type II tests
  anova_raw <- car::Anova(model, type = "II") %>%
    as.data.frame() %>%
    tibble::rownames_to_column("term") %>%
    as_tibble()
  
  stat_col <- names(anova_raw)[names(anova_raw) %in% c("LR Chisq", "Chisq")]
  p_col    <- names(anova_raw)[names(anova_raw) %in% c("Pr(>Chisq)", "Pr(>Chi)")]
  
  if (length(stat_col) == 0 || length(p_col) == 0) {
    stop(
      "Could not identify Type II test-statistic or p-value columns in car::Anova() output.\n",
      "Columns found were: ", paste(names(anova_raw), collapse = ", ")
    )
  }
  
  anova_tbl <- anova_raw %>%
    transmute(
      term      = term,
      statistic = as.numeric(.data[[stat_col[1]]]),
      p.value   = as.numeric(.data[[p_col[1]]])
    )
  
  out <- coef_tbl %>%
    left_join(ci_tbl, by = "term") %>%
    left_join(anova_tbl, by = "term") %>%
    mutate(
      irr      = exp(estimate),
      irr_low  = exp(conf.low),
      irr_high = exp(conf.high)
    ) %>%
    dplyr::select(
      term, estimate, std.error, statistic, p.value,
      conf.low, conf.high, irr, irr_low, irr_high
    )
  
  if (!is.null(model_label)) {
    out <- out %>% mutate(model = model_label, .before = 1)
  }
  
  out
}
# ═══════════════════════════════════════════════════════════════════════════════
# PRIMARY MODEL: hub_count (negative binomial)
# ═══════════════════════════════════════════════════════════════════════════════
rule("PRIMARY MODEL — hub_count (NB)")

m_primary <- glm.nb(
  pollinator_richness ~ hub_count + I(hub_count^2) + log_poll_effort + angiosperm_richness,
  data = env2
)

print(summary(m_primary))
table1 <- build_nb_results_table(m_primary)

rule("Primary model table")
print(table1)

# ---- DHARMa diagnostics ----
rule("DHARMa diagnostics — primary model")
sim_primary <- simulateResiduals(m_primary, n = 1000, plot = FALSE)
print(testDispersion(sim_primary))
print(testZeroInflation(sim_primary))

# ---- Write Table 1 ----
write_csv(table1, here("outputs", "tables", "Table1_main_model.csv"))
cat("\nSaved: outputs/tables/Table1_main_model.csv\n")

# ═══════════════════════════════════════════════════════════════════════════════
# SECONDARY MODEL: top_5_mean_degree (negative binomial)
# ═══════════════════════════════════════════════════════════════════════════════
rule("SECONDARY MODEL — top_5_mean_degree (NB)")

env2_sec <- env2 %>%
  drop_na(top_5_mean_degree)

cat("Parks used (secondary model): ", fmt_int(nrow(env2_sec)), "\n", sep = "")

m_secondary <- glm.nb(
  pollinator_richness ~ top_5_mean_degree + I(top_5_mean_degree^2) +
    log_poll_effort + angiosperm_richness,
  data = env2_sec
)

print(summary(m_secondary))
print(car::Anova(m_secondary, type = "II"))

tableS1_secondary <- build_nb_results_table(
  m_secondary,
  model_label = "top_5_mean_degree"
)

# ═══════════════════════════════════════════════════════════════════════════════
# SENSITIVITY ANALYSIS: vary hub-set size K = 3:10
# ═══════════════════════════════════════════════════════════════════════════════
rule("SENSITIVITY ANALYSIS — hub-set size K = 3:10")

fit_hub_model_for_K <- function(K, plant_roles_df, pbp, env_base) {
  hub_set <- plant_roles_df %>%
    slice_head(n = K) %>%
    pull(plant)
  
  hub_df <- pbp %>%
    group_by(poly_id) %>%
    summarise(hub_count = sum(plant %in% hub_set), .groups = "drop")
  
  dat <- env_base %>%
    dplyr::select(-any_of("hub_count")) %>%
    left_join(hub_df, by = "poly_id") %>%
    drop_na(hub_count, pollinator_richness, log_poll_effort, angiosperm_richness)
  
  m <- try(
    glm.nb(
      pollinator_richness ~ hub_count + I(hub_count^2) + log_poll_effort + angiosperm_richness,
      data = dat
    ),
    silent = TRUE
  )
  
  if (inherits(m, "try-error")) return(NULL)
  
  build_nb_results_table(m, model_label = paste0("hub_count_K", K)) %>%
    filter(term == "hub_count") %>%
    mutate(K = K, .before = 1)
}

plant_roles_df <- global_plant_deg %>%
  arrange(desc(degree))

Ks <- 3:10

sens_results <- purrr::map_dfr(
  Ks,
  fit_hub_model_for_K,
  plant_roles_df = plant_roles_df,
  pbp            = plants_by_park,
  env_base       = park_cov %>% mutate(poly_id = as.character(poly_id))
)

rule("Sensitivity results")
print(sens_results)

# ═══════════════════════════════════════════════════════════════════════════════
# PERMUTATION TEST: is the observed top-5 hub set unusually predictive?
# ═══════════════════════════════════════════════════════════════════════════════
rule("PERMUTATION TEST — set randomization (B = 5000)")

compute_hub_count <- function(pbp, plant_set) {
  pbp %>%
    group_by(poly_id) %>%
    summarise(hub_count = sum(plant %in% plant_set), .groups = "drop")
}

fit_lr_stat_nb <- function(env_base, pbp, plant_set, full_f, red_f) {
  hub_df <- compute_hub_count(pbp, plant_set)
  
  dat <- env_base %>%
    dplyr::select(-any_of("hub_count")) %>%
    left_join(hub_df, by = "poly_id") %>%
    drop_na(hub_count, pollinator_richness, log_poll_effort, angiosperm_richness)
  
  m0 <- try(glm.nb(red_f,  data = dat), silent = TRUE)
  m1 <- try(glm.nb(full_f, data = dat), silent = TRUE)
  
  if (inherits(m0, "try-error") || inherits(m1, "try-error")) {
    return(NA_real_)
  }
  
  as.numeric(2 * (logLik(m1) - logLik(m0)))
}

full_f <- pollinator_richness ~ hub_count + I(hub_count^2) + log_poll_effort + angiosperm_richness
red_f  <- pollinator_richness ~ log_poll_effort + angiosperm_richness

env_base_perm <- park_cov %>% mutate(poly_id = as.character(poly_id))
K             <- length(hub_plants)

lr_obs <- fit_lr_stat_nb(env_base_perm, plants_by_park, hub_plants, full_f, red_f)
cat("Observed LR statistic: ", fmt_num(lr_obs, 3), "\n", sep = "")
cat("Hub set size K:         ", K, "\n", sep = "")

plant_universe <- sort(unique(plants_by_park$plant))
B <- 5000

set.seed(42)
lr_perm <- replicate(B, {
  rand_set <- sample(plant_universe, size = K, replace = FALSE)
  fit_lr_stat_nb(env_base_perm, plants_by_park, rand_set, full_f, red_f)
})

lr_perm <- lr_perm[is.finite(lr_perm)]
p_emp   <- (sum(lr_perm >= lr_obs) + 1) / (length(lr_perm) + 1)

cat("Permutations retained:  ", fmt_int(length(lr_perm)), " / ", fmt_int(B), "\n", sep = "")
cat("Empirical p-value:      ", signif(p_emp, 3), "\n", sep = "")

rule("Permutation null quantiles")
print(quantile(lr_perm, c(0.50, 0.90, 0.95, 0.99), na.rm = TRUE))

# ═══════════════════════════════════════════════════════════════════════════════
# TABLE S1: robustness table (secondary model + sensitivity)
# ═══════════════════════════════════════════════════════════════════════════════
tableS1 <- bind_rows(
  tableS1_secondary,
  sens_results %>%
    dplyr::select(
      model, K, term, estimate, std.error, statistic, p.value,
      conf.low, conf.high, irr, irr_low, irr_high
    )
)

write_csv(tableS1, here("outputs", "tables", "TableS1_robustness.csv"))
cat("\nSaved: outputs/tables/TableS1_robustness.csv\n")

# ── Return for use when sourced ───────────────────────────────────────────────
invisible(list(
  env2         = env2,
  env2_sec     = env2_sec,
  m_primary    = m_primary,
  m_secondary  = m_secondary,
  table1       = table1,
  tableS1      = tableS1,
  sens_results = sens_results,
  lr_perm      = lr_perm,
  lr_obs       = lr_obs,
  p_emp        = p_emp,
  hub_plants   = hub_plants
))
