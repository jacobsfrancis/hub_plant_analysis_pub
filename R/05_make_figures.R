# R/05_make_figures.R
#
# Purpose: Produce all manuscript figures.
#
# Requires objects produced by 01–04 to already exist in the environment
# (analysis_run.R sources them in sequence before calling this script).
#
# Objects expected (created upstream):
#   interactions_clean, plant_roles, hub_plants, g   – from 01
#   env2, env2_sec, m_primary, m_secondary            – from 04
#   sens_results                                      – from 04
#   lr_perm, lr_obs, p_emp                            – from 04
#
# Outputs (PDF + PNG):
#   outputs/figures/Fig1_study_area_data_availablity.(pdf|png)
#   outputs/figures/Fig2_hubs_and_network.(pdf|png)
#   outputs/figures/Fig3_partial_effect_hub_count.(pdf|png)
#   outputs/figures/FigS1_partial_effect_top5_mean_degree.(pdf|png)
#   outputs/figures/FigS2_hub_set_sensitivity_IRR.(pdf|png)
#   outputs/figures/FigS3_permutation_null.(pdf|png)
#
# Additional non-manuscript outputs:
#   outputs/figures/NotPublished_degree_distribution.(pdf|png)
#   outputs/figures/NotPublished_partial_effect_sampling_effort.(pdf|png)
# ─────────────────────────────────────────────────────────────────────────────

suppressPackageStartupMessages({
  library(here)
  library(tidyverse)
  library(ggplot2)
  library(patchwork)
  library(ggraph)
  library(igraph)
  library(sf)
  library(cowplot)
  library(tigris)
})

source(here("R", "utils.R"))

fmt_num <- function(x, digits = 2) formatC(x, format = "f", digits = digits, big.mark = ",")

save_fig <- function(filename, plot, width = 7.5, height = 4.5, dpi = 400) {
  base <- here("outputs", "figures", filename)
  dir.create(here("outputs", "figures"), showWarnings = FALSE, recursive = TRUE)
  ggsave(paste0(base, ".pdf"), plot, width = width, height = height)
  ggsave(paste0(base, ".png"), plot, width = width, height = height, dpi = dpi)
  cat("Saved:", paste0(base, ".pdf|.png\n"))
}

# helper to match fill and color ramps when needed
match_fill_color_scales <- function(limits = NULL, name = waiver()) {
  cols <- our_fill_grad$palette(seq(0, 1, length.out = 100))
  list(
    scale_fill_gradientn(colours = cols, limits = limits, name = name),
    scale_color_gradientn(colours = cols, limits = limits, name = name)
  )
}

# ═══════════════════════════════════════════════════════════════════════════════
# FIG 1 — Study Site and Data Distribution
# ═══════════════════════════════════════════════════════════════════════════════

# read in broward county urban border shapefile and Broward county parks shapefile
broward_urban <- st_read("shapefiles/Broward_urban_border.shp", quiet = TRUE)
parks <- st_read("shapefiles/Broward_parks.shp", quiet = TRUE)

# Convert broward county urban area shapefile to lat/long
broward_urban <- st_transform(broward_urban, st_crs(parks))

# download Florida counties
fl_counties <- counties(state = "FL", cb = TRUE, class = "sf")

# make seperate files for broward county and "other counties"
broward <- fl_counties %>%
  filter(NAME == "Broward")

other_counties <- fl_counties %>%
  filter(NAME != "Broward")

# plot of study area
broward_loc <- ggplot() +
  geom_sf(
    data = other_counties,
    fill = "grey85",
    color = "white",
    linewidth = 0.5
  ) +
  geom_sf(
    data = broward,
    fill = "#6C00C7",
    linewidth = 0.3
  ) +
  labs(title = "Study Area") +
  theme_void() +
  theme(
    plot.title = element_text(size = 10)
  )

# get number of interactions per park
interactions_per_park <- interactions_clean %>%
  group_by(park) %>%
  summarise(Observations = n(), .groups = "drop")

parks <- left_join(parks, interactions_per_park, by = "park")

# plot of parks in Broward by observation count
park_obs <- ggplot() +
  geom_sf(
    data = broward_urban,
    fill = "grey95",
    color = "black",
    linewidth = 0.4
  ) +
  geom_sf(
    data = parks,
    aes(fill = Observations, color = Observations),
    linewidth = 1
  ) +
  our_fill_grad +
  scale_color_gradientn(
    colours = our_fill_grad$palette(seq(0, 1, length.out = 100)),
    limits = our_fill_grad$limits
  ) +
  guides(color = "none") +
  theme_void()

fig1 <- ggdraw() +
  draw_plot(park_obs, x = 0, y = 0, width = 1, height = 1) +
  draw_plot(broward_loc, x = 0, y = 0.55, width = 0.35, height = 0.35)

fig1
save_fig("Fig1_study_area_data_availablity", fig1, width = 5, height = 5)

# ═══════════════════════════════════════════════════════════════════════════════
# FIG 2 — Hub plants + global bipartite network
# ═══════════════════════════════════════════════════════════════════════════════

# Panel A: scatter (total visits vs unique pollinators)
inter_gp <- interactions_clean %>%
  group_by(plant) %>%
  summarise(
    unique_pollinators = n_distinct(visitor, na.rm = TRUE),
    total_visits       = n(),
    .groups            = "drop"
  ) %>%
  filter(total_visits >= 20) %>%
  arrange(desc(unique_pollinators))

top_n_plants <- 12

# IMPORTANT: choose top plants by DEGREE (unique_pollinators), not total visits
inter_top <- inter_gp %>%
  slice_max(order_by = unique_pollinators, n = top_n_plants, with_ties = FALSE) %>%
  mutate(flower_sp = forcats::fct_reorder(plant, unique_pollinators))

p_scatter <- ggplot(inter_top, aes(x = total_visits, y = unique_pollinators)) +
  geom_point(
    aes(fill = unique_pollinators),
    shape = 21, size = 4.8, color = "black", stroke = 0.7
  ) +
  our_fill_grad +
  labs(x = "Total visits", y = "Unique pollinators", fill = "Pollinator richness") +
  our_theme

# Panel B: ranked bar chart BY DEGREE
p_bar <- ggplot(inter_top, aes(y = flower_sp, x = unique_pollinators)) +
  geom_col(
    aes(fill = unique_pollinators),
    width = 0.75,
    color = "black",
    linewidth = 0.25
  ) +
  our_fill_grad +
  labs(x = "Plant degree (no. unique pollinator taxa)", y = NULL, fill = "Pollinator richness") +
  our_theme

# Panel C: global bipartite network
V(g)$type       <- ifelse(grepl("^PLANT__", V(g)$name), "plant", "pollinator")
V(g)$plant_name <- ifelse(V(g)$type == "plant", sub("^PLANT__", "", V(g)$name), NA_character_)
V(g)$deg        <- degree(g)
V(g)$is_hub     <- FALSE
V(g)$is_hub[V(g)$type == "plant"] <-
  V(g)$plant_name[V(g)$type == "plant"] %in% hub_plants

set.seed(123)
p_net <- ggraph(g, layout = "fr") +
  geom_edge_link(alpha = 0.35, linewidth = 0.4, colour = "grey75") +
  geom_node_point(
    data = function(x) filter(x, type == "pollinator"),
    shape = 21, size = 1.4, stroke = 0.2, fill = "grey80", color = "grey35"
  ) +
  geom_node_point(
    data = function(x) filter(x, type == "plant"),
    aes(fill = deg, size = deg),
    shape = 21, stroke = 0.25, color = "grey20"
  ) +
  geom_node_point(
    data = function(x) filter(x, type == "plant", is_hub),
    shape = 21, size = 5.4, fill = NA, color = "black", stroke = 1.1
  ) +
  our_fill_grad +
  scale_size_continuous(range = c(2.2, 6.2), guide = "none") +
  theme_void(base_size = 12) +
  theme(
    legend.position = "none",
    plot.margin     = margin(5, 5, 5, 5),
    plot.background = element_rect(fill = "white", color = NA)
  )

fig2 <- (p_scatter + p_bar) / p_net +
  plot_layout(heights = c(2, 1.3)) +
  plot_annotation(tag_levels = "A")

fig2
save_fig("Fig2_hubs_and_network", fig2, width = 7.5, height = 7.5)

# ═══════════════════════════════════════════════════════════════════════════════
# Supplemental only for giggles — Global plant degree distribution
# ═══════════════════════════════════════════════════════════════════════════════

plot_roles <- plant_roles %>%
  mutate(is_hub = plant %in% hub_plants)

figDegDist <- ggplot(plot_roles, aes(x = degree)) +
  geom_histogram(
    aes(fill = is_hub),
    binwidth = 1, color = "black", linewidth = 0.25
  ) +
  scale_fill_manual(
    values = c(`FALSE` = nonhub_col, `TRUE` = hub_col),
    labels = c(`FALSE` = "Other plants", `TRUE` = "Hub plants (top 5)"),
    name   = NULL
  ) +
  geom_vline(
    xintercept = min(plant_roles$degree[plant_roles$plant %in% hub_plants]),
    linetype = "dashed", color = "grey30", linewidth = 0.8
  ) +
  labs(
    x = "Plant degree (no. unique pollinator taxa)",
    y = "Number of plant species"
  ) +
  our_theme +
  theme(legend.position = "right")

figDegDist
save_fig("NotPublished_degree_distribution", figDegDist, width = 6.5, height = 4)

# ═══════════════════════════════════════════════════════════════════════════════
# FIG 3 — MAIN “money plot”: Partial effect of hub_count (primary model)
# ═══════════════════════════════════════════════════════════════════════════════

# Extract p-values for hub_count terms (linear and quadratic) for annotation
coef_tab <- summary(m_primary)$coefficients
p_lin <- coef_tab["hub_count", "Pr(>|z|)"]

quad_name <- grep(
  "I\\(hub_count\\^2\\)|hub_count2|hub_count_sq|hub_count:hub_count",
  rownames(coef_tab),
  value = TRUE
)
p_quad <- if (length(quad_name) >= 1) coef_tab[quad_name[1], "Pr(>|z|)"] else NA_real_

p_lab <- paste0(
  "Model terms: hub_count p = ", signif(p_lin, 3),
  if (!is.na(p_quad)) paste0(", hub_count² p = ", signif(p_quad, 3)) else ""
)

eff0 <- median(env2$log_poll_effort, na.rm = TRUE)
ang0 <- median(env2$angiosperm_richness, na.rm = TRUE)

hub_min <- min(env2$hub_count, na.rm = TRUE)
hub_max <- max(env2$hub_count, na.rm = TRUE)

hub_grid <- tibble(
  hub_count           = seq(hub_min, hub_max, by = 1),
  log_poll_effort     = eff0,
  angiosperm_richness = ang0
)

pred_hub <- predict(m_primary, newdata = hub_grid, type = "link", se.fit = TRUE)

hub_grid <- hub_grid %>%
  mutate(
    fit = exp(pred_hub$fit),
    lwr = exp(pred_hub$fit - 1.96 * pred_hub$se.fit),
    upr = exp(pred_hub$fit + 1.96 * pred_hub$se.fit)
  )

# segment dataframe so the line changes color along hub richness
hub_line_df <- hub_grid %>%
  arrange(hub_count) %>%
  mutate(
    xend = lead(hub_count),
    yend = lead(fit),
    hub_richness = (hub_count + lead(hub_count)) / 2
  ) %>%
  filter(!is.na(xend), !is.na(yend), !is.na(hub_richness))

fig3 <- ggplot(hub_grid, aes(x = hub_count, y = fit)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.25, fill = "grey70") +
  geom_segment(
    data = hub_line_df,
    aes(
      x = hub_count,
      y = fit,
      xend = xend,
      yend = yend,
      color = hub_richness
    ),
    linewidth = 1.4,
    lineend = "round"
  ) +
  geom_point(
    aes(fill = hub_count),
    shape = 21,
    size = 2.8,
    color = "black",
    stroke = 0.3
  ) +
  scale_x_continuous(breaks = seq(hub_min, hub_max, by = 1)) +
  match_fill_color_scales(
    limits = c(hub_min, hub_max),
    name = "Hub richness"
  ) +
  annotate(
    "text",
    x = hub_min,
    y = Inf,
    label = p_lab,
    hjust = 0,
    vjust = 1.2,
    size = 3.3,
    color = "grey15"
  ) +
  labs(
    x = "Hub plant richness (hub_count)",
    y = "Predicted pollinator richness\n(holding effort and angiosperm richness at medians)"
  ) +
  our_theme

fig3
save_fig("Fig3_partial_effect_hub_count", fig3, width = 6.5, height = 4)

# ═══════════════════════════════════════════════════════════════════════════════
# FIG S1 — Sensitivity: Partial effect of top_5_mean_degree (secondary model)
# ═══════════════════════════════════════════════════════════════════════════════

eff0_sec <- median(env2_sec$log_poll_effort, na.rm = TRUE)
ang0_sec <- median(env2_sec$angiosperm_richness, na.rm = TRUE)
td_min   <- min(env2_sec$top_5_mean_degree, na.rm = TRUE)
td_max   <- max(env2_sec$top_5_mean_degree, na.rm = TRUE)

td_grid <- tibble(
  top_5_mean_degree   = seq(td_min, td_max, length.out = 200),
  log_poll_effort     = eff0_sec,
  angiosperm_richness = ang0_sec
)

pred_td <- predict(m_secondary, newdata = td_grid, type = "link", se.fit = TRUE)

td_grid <- td_grid %>%
  mutate(
    fit = exp(pred_td$fit),
    lwr = exp(pred_td$fit - 1.96 * pred_td$se.fit),
    upr = exp(pred_td$fit + 1.96 * pred_td$se.fit)
  )

figS1 <- ggplot(td_grid, aes(x = top_5_mean_degree, y = fit)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.25) +
  geom_line(linewidth = 1.2) +
  labs(
    x = "Mean degree of top-5 plants present (top_5_mean_degree)",
    y = "Predicted pollinator richness"
  ) +
  our_theme

figS1
save_fig("FigS1_partial_effect_top5_mean_degree", figS1, width = 6.5, height = 4)

# ═══════════════════════════════════════════════════════════════════════════════
# Not in supplement but for giggles — Partial effect of sampling effort
# ═══════════════════════════════════════════════════════════════════════════════

# Vary log_poll_effort over observed range, hold hub_count and angiosperm richness at medians
hub0    <- median(env2$hub_count, na.rm = TRUE)
eff_min <- min(env2$log_poll_effort, na.rm = TRUE)
eff_max <- max(env2$log_poll_effort, na.rm = TRUE)

eff_grid <- tibble(
  hub_count           = hub0,
  log_poll_effort     = seq(eff_min, eff_max, length.out = 200),
  angiosperm_richness = ang0
)

pred_eff <- predict(m_primary, newdata = eff_grid, type = "link", se.fit = TRUE)

eff_grid <- eff_grid %>%
  mutate(
    fit = exp(pred_eff$fit),
    lwr = exp(pred_eff$fit - 1.96 * pred_eff$se.fit),
    upr = exp(pred_eff$fit + 1.96 * pred_eff$se.fit)
  )

figSNull <- ggplot(eff_grid, aes(x = log_poll_effort, y = fit)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.25) +
  geom_line(linewidth = 1.2) +
  labs(
    x = "Pollinator sampling effort (log(observations + 1))",
    y = "Predicted pollinator richness\n(holding hub_count and angiosperm richness at medians)"
  ) +
  our_theme

figSNull
save_fig("NotPublished_partial_effect_sampling_effort", figSNull, width = 6.5, height = 4)

# ═══════════════════════════════════════════════════════════════════════════════
# FIG S2 — Sensitivity to hub-set size (IRR for linear hub_count term)
# ═══════════════════════════════════════════════════════════════════════════════

if (!exists("sens_results")) {
  stop("sens_results was not found. Make sure 04_fit_models.R creates it before running 05_make_figures.R.")
}

sens_results_plot <- sens_results %>%
  mutate(K = as.numeric(K)) %>%
  arrange(K)

figS2 <- ggplot(sens_results_plot, aes(x = K, y = irr)) +
  geom_ribbon(
    aes(ymin = irr_low, ymax = irr_high),
    fill = "grey70",
    alpha = 0.45
  ) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "grey45",
    linewidth = 0.8
  ) +
  geom_line(linewidth = 1.2, color = "black") +
  geom_point(
    aes(fill = K),
    shape = 21,
    size = 3.2,
    color = "black",
    stroke = 0.3
  ) +
  scale_x_continuous(breaks = sort(unique(sens_results_plot$K))) +
  our_fill_grad +
  labs(
    x = "Hub-set size (K)",
    y = "IRR for hub_count (95% CI)",
    fill = "Hub-set size"
  ) +
  annotate(
    "text",
    x = max(sens_results_plot$K, na.rm = TRUE),
    y = Inf,
    label = "IRR > 1 indicates positive association with pollinator richness",
    hjust = 1,
    vjust = 1.4,
    size = 3.3,
    color = "grey15"
  ) +
  our_theme

figS2
save_fig("FigS2_hub_set_sensitivity_IRR", figS2, width = 6.5, height = 4)

# ═══════════════════════════════════════════════════════════════════════════════
# FIG S3 — Permutation null distribution (set randomization)
# ═══════════════════════════════════════════════════════════════════════════════

perm_df <- tibble(lr = lr_perm)

figS3 <- ggplot(perm_df, aes(x = lr)) +
  geom_histogram(
    fill = nonhub_col,
    color = "black",
    linewidth = 0.2,
    bins = 60,
    alpha = 0.85
  ) +
  geom_vline(xintercept = lr_obs, color = hub_col, linewidth = 1.3) +
  annotate(
    "text",
    x     = lr_obs,
    y     = Inf,
    vjust = 1.4,
    hjust = -0.08,
    label = paste0(
      "Observed LR = ", fmt_num(lr_obs, 2),
      "\nEmpirical p = ", signif(p_emp, 3)
    ),
    size  = 3.5,
    color = "grey15"
  ) +
  labs(
    x = "Likelihood ratio (LR)",
    y = "Count (random plant sets)"
  ) +
  our_theme

figS3
save_fig("FigS3_permutation_null", figS3, width = 6.5, height = 4)

cat("\nAll figures saved to outputs/figures/\n")