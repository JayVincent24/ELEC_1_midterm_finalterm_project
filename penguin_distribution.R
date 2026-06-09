# =============================================================================
# Project 1: Categorical Distributions & Morphized Anatomy
# Palmer Penguins – Physiological Variation Dashboard
# =============================================================================

# ── 1. Install & Load Packages ───────────────────────────────────────────────
if (!requireNamespace("palmerpenguins", quietly = TRUE)) {
  install.packages("palmerpenguins")
}
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}
if (!requireNamespace("dplyr", quietly = TRUE)) {
  install.packages("dplyr")
}
if (!requireNamespace("patchwork", quietly = TRUE)) {
  install.packages("patchwork")
}

library(palmerpenguins)
library(ggplot2)
library(dplyr)
library(patchwork)

# ── 2. Load & Prepare Data ───────────────────────────────────────────────────
data("penguins")

# Remove rows with missing values to avoid warnings in plots
penguins_clean <- penguins |>
  filter(!is.na(bill_length_mm),
         !is.na(bill_depth_mm),
         !is.na(flipper_length_mm),
         !is.na(body_mass_g),
         !is.na(sex))

# ── 3. Define Custom Color Palette (one color per species) ───────────────────
species_colors <- c(
  "Adelie"    = "#E07B39",   # warm orange
  "Chinstrap" = "#6A5ACD",   # slate blue-purple
  "Gentoo"    = "#2E8B57"    # sea green
)

# ── 4. Define Shared Theme ───────────────────────────────────────────────────
penguin_theme <- theme_minimal(base_size = 11) +
  theme(
    # Panel & background
    plot.background  = element_rect(fill = "#F7F4EF", color = NA),
    panel.background = element_rect(fill = "#FDFAF6", color = NA),
    panel.grid.major = element_line(color = "#E0D8CE", linewidth = 0.4),
    panel.grid.minor = element_blank(),

    # Facet strip labels
    strip.background = element_rect(fill = "#2B2B2B", color = NA),
    strip.text       = element_text(color = "white", face = "bold",
                                    size = 10, margin = margin(4, 0, 4, 0)),

    # Axes
    axis.title       = element_text(color = "#3A3A3A", face = "bold", size = 9),
    axis.text        = element_text(color = "#5A5A5A", size = 8),
    axis.ticks       = element_line(color = "#BBBBBB"),

    # Legend
    legend.position  = "none",   # species shown via facet labels & fill

    # Titles & captions
    plot.title       = element_text(face = "bold", size = 14,
                                    color = "#1A1A1A", hjust = 0,
                                    margin = margin(b = 4)),
    plot.subtitle    = element_text(size = 9, color = "#555555",
                                    hjust = 0, margin = margin(b = 10)),
    plot.caption     = element_text(size = 7.5, color = "#888888",
                                    hjust = 1, margin = margin(t = 8)),
    plot.margin      = margin(12, 12, 8, 12)
  )

# ── 5. Helper: Build One Violin + Boxplot Panel ──────────────────────────────
#   yvar  : quoted column name (string)
#   ylabel: axis label text
make_panel <- function(yvar, ylabel, title, subtitle) {
  ggplot(penguins_clean,
         aes(x = species, y = .data[[yvar]], fill = species)) +

    # Violin – shows full density shape
    geom_violin(trim = FALSE, alpha = 0.75, color = NA, scale = "width") +

    # Boxplot overlay – marks exact quartiles & median; transparent fill
    geom_boxplot(width = 0.18, alpha = 0.35, color = "#2B2B2B",
                 outlier.shape = 21, outlier.size = 1.4,
                 outlier.fill  = "white", outlier.color = "#2B2B2B",
                 outlier.alpha = 0.6, linewidth = 0.5) +

    # Facet by species (one column each)
    facet_wrap(~ species, nrow = 1, scales = "free_x") +

    scale_fill_manual(values = species_colors) +

    labs(
      title    = title,
      subtitle = subtitle,
      x        = NULL,
      y        = ylabel,
      caption  = "Data: Palmer Penguins (Horst, Hill & Gorman 2020) | Outliers shown as open circles"
    ) +

    penguin_theme +
    # Hide redundant x-axis text (species name already in strip)
    theme(axis.text.x = element_blank(),
          axis.ticks.x = element_blank())
}

# ── 6. Build the Four Trait Panels ───────────────────────────────────────────
p_mass <- make_panel(
  yvar     = "body_mass_g",
  ylabel   = "Body Mass (g)",
  title    = "Body Mass",
  subtitle = "Overall size proxy; Gentoo notably heavier"
)

p_flipper <- make_panel(
  yvar     = "flipper_length_mm",
  ylabel   = "Flipper Length (mm)",
  title    = "Flipper Length",
  subtitle = "Locomotion; positively correlated with body mass"
)

p_bill_l <- make_panel(
  yvar     = "bill_length_mm",
  ylabel   = "Bill Length (mm)",
  title    = "Bill Length",
  subtitle = "Foraging reach; Chinstrap & Gentoo overlap Adelie"
)

p_bill_d <- make_panel(
  yvar     = "bill_depth_mm",
  ylabel   = "Bill Depth (mm)",
  title    = "Bill Depth",
  subtitle = "Bite force proxy; Adelie & Chinstrap clearly deeper"
)

# ── 7. Compose Multi-Panel Layout with patchwork ─────────────────────────────
#   2 rows × 2 columns, shared title block
dashboard <- (p_mass | p_flipper) / (p_bill_l | p_bill_d) +
  plot_annotation(
    title    = "Physiological Variation Among Antarctic Penguin Species",
    subtitle = paste0(
      "Violin plots show trait-density distributions; inner boxplots mark Q1–Q3 and median.\n",
      "Panels faceted by species: Adelie (orange) · Chinstrap (purple) · Gentoo (green)  |  ",
      "n = ", nrow(penguins_clean), " individuals (complete cases)"
    ),
    caption  = "Source: palmerpenguins R package  •  Kristen Gorman / Palmer Station LTER",
    theme    = theme(
      plot.background = element_rect(fill = "#F7F4EF", color = NA),
      plot.title      = element_text(face = "bold", size = 16,
                                     color = "#1A1A1A", margin = margin(b = 4)),
      plot.subtitle   = element_text(size = 9, color = "#555555",
                                     margin = margin(b = 10)),
      plot.caption    = element_text(size = 7.5, color = "#888888", hjust = 1),
      plot.margin     = margin(16, 16, 10, 16)
    )
  )

# ── 8. Save High-Resolution PNG ──────────────────────────────────────────────
output_path <- "penguin_anatomy_dashboard.png"

ggsave(
  filename = output_path,
  plot     = dashboard,
  width    = 14,      # inches
  height   = 10,      # inches
  dpi      = 300,     # publication-quality resolution
  bg       = "#F7F4EF"
)

message("✔  Saved → ", output_path)
