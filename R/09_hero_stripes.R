# =============================================================================
# 09_hero_stripes.R
# Make the home page hero background: one stripe per week of rash onset, from
# the first week of 2025 to the latest week PHAC reports, coloured by the
# number of cases that week. Quiet weeks are mint (the hero colour), so the
# outbreak shows as a band of orchid and plum that rises and fades.
#
# Colour follows the square root of the weekly count, so smaller waves still
# show next to the spring 2025 peak. This is decoration: the epidemic curve on
# the Outbreak page is the chart to read.
#
# Input:  data-raw/derived/weekly_canada.csv (made by R/02_weekly.R)
# Output: figures/hero_stripes.png (in Git so the site can show it)
#
# Run from the project folder, in Terminal:  Rscript R/09_hero_stripes.R
# =============================================================================
suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
})

weekly <- readr::read_csv("data-raw/derived/weekly_canada.csv", show_col_types = FALSE) |>
  arrange(week_start) |>
  mutate(i = row_number())

# Mint (no cases), orchid, plum, dark plum (the busiest week)
stripes <- ggplot(weekly, aes(x = i, y = 1, fill = sqrt(cases))) +
  geom_tile(width = 1) +
  scale_fill_gradientn(colours = c("#4FE0B6", "#E9A6D6", "#8B1E7E", "#4A0F43"),
                       values = c(0, 0.25, 0.65, 1),
                       limits = c(0, sqrt(max(weekly$cases))), guide = "none") +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_void()

dir.create("figures", showWarnings = FALSE)
ggsave("figures/hero_stripes.png", stripes, width = 16, height = 6, dpi = 150)
message("Saved figures/hero_stripes.png (", nrow(weekly), " weeks, busiest week ",
        max(weekly$cases), " cases)")
