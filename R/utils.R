# R/utils.R
# Shared helpers, theme, and colour palette
# ─────────────────────────────────────────────────────────────────────────────

# ---- Formatting helpers ----
fmt_int <- function(x) formatC(x, format = "f", big.mark = ",", digits = 0)
fmt_num <- function(x, digits = 2) formatC(x, format = "f", digits = digits, big.mark = ",")
rule    <- function(title) cat("\n", paste0("---- ", title, " ----\n"), sep = "")

# ---- Colour palette (consistent across all figures) ----
cols_grad  <- c("#6C00C7", "#98EAFF", "#43FF00")
hub_col    <- "#43FF00"
nonhub_col <- "#6C00C7"

our_color_grad <- ggplot2::scale_color_gradientn(colors = cols_grad)
our_fill_grad  <- ggplot2::scale_fill_gradientn(colors  = cols_grad)
our_colors     <- ggplot2::scale_fill_manual(values = c(hub_col, nonhub_col))

# ---- Shared ggplot theme ----
our_theme <- ggplot2::theme_minimal(base_size = 11) +
  ggplot2::theme(
    panel.background = ggplot2::element_rect(fill = "white", color = NA),
    plot.background  = ggplot2::element_rect(fill = "white", color = NA),
    panel.grid       = ggplot2::element_blank(),
    panel.border     = ggplot2::element_rect(fill = NA, color = "grey40"),
    legend.position  = "none",
    axis.text        = ggplot2::element_text(size = 9),
    axis.title       = ggplot2::element_text(size = 10)
  )
