# ============================================================
# Project 2: Correlation Analysis & Statistical Trends (Final)
# Biometric Correlations Among Marine Wildlife (Penguins)
# ============================================================

# ── 1. Load Required Libraries ──────────────────────────────
library(ggplot2)       # Core plotting
library(dplyr)         # Data wrangling
library(palmerpenguins) # Dataset: penguins

# ── 2. Wrangle: Clean & Filter NA Values ────────────────────
penguins_clean <- penguins %>%
  filter(
    !is.na(flipper_length_mm),
    !is.na(bill_length_mm),
    !is.na(species),
    !is.na(island)
  )

# Quick sanity check
cat("Rows after removing NAs:", nrow(penguins_clean), "\n")
cat("Species present:", levels(penguins_clean$species), "\n")
cat("Islands present:", levels(penguins_clean$island), "\n")

# ── 3. Build the Scatterplot ─────────────────────────────────
penguin_plot <- ggplot(
    data    = penguins_clean,
    mapping = aes(
      x     = bill_length_mm,      # x-axis: bill length
      y     = flipper_length_mm,   # y-axis: flipper length
      color = species,             # colour-code by species
      shape = island               # distinct shape per island
    )
  ) +

  # ── Primary Scatter Layer ──────────────────────────────────
  geom_point(
    size  = 3,    # enlarged dots for visual hierarchy
    alpha = 0.80  # slight transparency to reduce overplotting
  ) +

  # ── Trend Line: Global Linear Model (all species combined) ─
  # A single continuous trendline across all data points with
  # a semi-transparent standard-error ribbon.
  geom_smooth(
    mapping = aes(
      x = bill_length_mm,
      y = flipper_length_mm
    ),
    method    = "lm",          # linear regression smoother
    formula   = y ~ x,
    inherit.aes = FALSE,       # ignore colour/shape grouping
    color     = "#2c3e50",     # dark neutral line
    fill      = "#95a5a6",     # muted grey SE band
    alpha     = 0.25,          # transparent SE band
    linewidth = 1.2,
    se        = TRUE           # display standard error bands
  ) +

  # ── Colour Palette ─────────────────────────────────────────
  scale_color_manual(
    values = c(
      "Adelie"    = "#E76F51",   # warm coral
      "Chinstrap" = "#2A9D8F",   # teal
      "Gentoo"    = "#457B9D"    # steel blue
    )
  ) +

  # ── Shape Scale ────────────────────────────────────────────
  scale_shape_manual(
    values = c(
      "Biscoe"    = 16,   # filled circle
      "Dream"     = 17,   # filled triangle
      "Torgersen" = 15    # filled square
    )
  ) +

  # ── Labels ─────────────────────────────────────────────────
  labs(
    title    = "Flipper Length vs. Bill Length in Palmer Penguins",
    subtitle = "Positive biometric correlation across three species and islands\nLinear trend with 95% standard error band",
    x        = "Bill Length (mm)",
    y        = "Flipper Length (mm)",
    color    = "Species",
    shape    = "Island",
    caption  = "Data: palmerpenguins package | Method: lm (geom_smooth)"
  ) +

  # ── Theme ──────────────────────────────────────────────────
  theme_minimal(base_size = 13) +
  theme(
    plot.title       = element_text(face = "bold", size = 15, margin = margin(b = 6)),
    plot.subtitle    = element_text(color = "grey40", size = 10, margin = margin(b = 12)),
    plot.caption     = element_text(color = "grey55", size = 8),
    legend.position  = "right",
    legend.title     = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey90")
  )

# ── 4. Render the Plot ───────────────────────────────────────
print(penguin_plot)

# ── 5. Optional: Save to File ───────────────────────────────
# Uncomment the lines below to export as PNG / PDF
#
# ggsave(
#   filename = "penguin_correlation.png",
#   plot     = penguin_plot,
#   width    = 9,
#   height   = 6,
#   dpi      = 300
# )
#
# ggsave(
#   filename = "penguin_correlation.pdf",
#   plot     = penguin_plot,
#   width    = 9,
#   height   = 6
# )

cat("\nPlot rendered successfully.\n")


ggsave("penguin_plot.png", plot = penguin_plot, width = 9, height = 6, dpi = 300)