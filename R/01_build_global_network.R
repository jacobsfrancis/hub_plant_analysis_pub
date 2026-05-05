# R/01_build_global_network.R
#
# Purpose: Read curated interactions, build the global bipartite plant–pollinator
#          network, compute per-plant degree, and define the hub set (top 5 by degree).
#
# Inputs:  data_raw/interactions_data_4_4_2025.csv
# Outputs: data_derived/global_plant_degree.csv   (all plants + degree)
#          data_derived/hub_plants.csv             (hub set, top 5)
# ─────────────────────────────────────────────────────────────────────────────

suppressPackageStartupMessages({
  library(here)
  library(tidyverse)
  library(lubridate)
  library(igraph)
})

source(here("R", "utils.R"))

rule("01 — Build global plant–pollinator network")

# ---- 1. Read curated interactions ----
interactions_raw <- read_csv(
  here("data_raw", "interactions_data_4_4_2025.csv"),
  show_col_types = FALSE
)

cat("Raw interactions read: ", fmt_int(nrow(interactions_raw)), "\n", sep = "")

# ---- 2. Clean: construct plant name ----
# Plant = paste(Flower_Genus, Flower_species); use genus alone when species is NA/empty
interactions_clean.5 <- interactions_raw %>%
  rename(
    park     = `Park name`,
    visitor  = `Taxon name`,
    date_raw = `Observed on`
  ) %>%
  mutate(
    date = mdy(date_raw),
    plant = case_when(
      is.na(Flower_Genus) | Flower_Genus == ""               ~ NA_character_,
      is.na(Flower_species) | Flower_species == ""           ~ Flower_Genus,
      TRUE                                                   ~ paste(Flower_Genus, Flower_species)
    )
  ) %>%
  filter(!is.na(plant), !is.na(visitor), visitor != "")

cat("After cleaning (non-NA plant + visitor): ", fmt_int(nrow(interactions_clean.5)), "\n", sep = "")

interactions_clean <- interactions_clean.5 %>%
  filter(FLW_ID_Conf %in% c("100%", ">80%"))

cat("After cleaning (non-NA plant + visitor): ", fmt_int(nrow(interactions_clean)), "\n", sep = "")

# ---- 3. Binary edges: unique plant–pollinator pairs ----
edges_global <- interactions_clean %>%
  distinct(plant, visitor) %>%
  mutate(
    plant_node = paste0("PLANT__", plant),
    visit_node = paste0("VIS__",   visitor)
  ) %>%
  dplyr::select(from = plant_node, to = visit_node)

cat("Unique plant–pollinator pairs (edges): ", fmt_int(nrow(edges_global)), "\n", sep = "")

# ---- 4. Build igraph bipartite network ----
g <- graph_from_data_frame(edges_global, directed = FALSE)

is_plant   <- grepl("^PLANT__", V(g)$name)
plant_nodes <- V(g)$name[is_plant]

# ---- 5. Compute plant degree (number of distinct pollinator taxa) ----
plant_degree_vec <- degree(g, v = plant_nodes)

plant_roles <- tibble(
  plant  = sub("^PLANT__", "", plant_nodes),
  degree = as.integer(plant_degree_vec)
) %>%
  arrange(desc(degree))

rule("Plant degree summary")
cat("Total plant species in network: ", fmt_int(nrow(plant_roles)), "\n", sep = "")
cat("Degree range: ", min(plant_roles$degree), "–", max(plant_roles$degree), "\n", sep = "")
print(head(plant_roles, 10))

# ---- 6. Define hub set: top 5 by global degree ----
hub_plants <- plant_roles %>%
  slice_head(n = 5) %>%
  pull(plant)

rule("Hub plants (top 5 by global degree)")
print(hub_plants)

# ---- 7. Save outputs ----
write_csv(plant_roles, here("data_derived", "global_plant_degree.csv"))
write_csv(
  tibble(plant = hub_plants, rank = seq_along(hub_plants)),
  here("data_derived", "hub_plants.csv")
)

cat("\nSaved: data_derived/global_plant_degree.csv\n")
cat("Saved: data_derived/hub_plants.csv\n")

# Return objects invisibly for use when sourced
invisible(list(
  interactions_clean = interactions_clean,
  plant_roles        = plant_roles,
  hub_plants         = hub_plants,
  g                  = g
))
