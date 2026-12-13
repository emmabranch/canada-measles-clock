# 03_epicurve.R
# Epidemic curve: weekly measles cases in Canada by week of rash onset, 2025
# to the latest report, with key dates marked. Saves figures/epicurve.png.

suppressPackageStartupMessages(library(dplyr))
library(readr)
library(ggplot2)
source("R/theme_eb.R")
eb_use("canada-measles-clock")

weekly <- read_csv("data-raw/derived/weekly_canada.csv", show_col_types = FALSE)

# Key dates (sources on the Methods page)
lost_status <- as.Date("2025-11-10")   # PAHO: Canada loses elimination status
# Last outbreak-linked rash onset: Manitoba, 2026 week 31 (2 to 8 August 2026)
last_onset  <- as.Date("2026-01-04") + 7 * 30

recent_from <- min(weekly$week_start[weekly$recent])
ymax <- max(weekly$cases)

p <- ggplot(weekly, aes(week_start, cases)) +
  # Recent weeks are shaded: counts there are likely to rise
  annotate("rect", xmin = recent_from - 3.5, xmax = max(weekly$week_start) + 3.5,
           ymin = 0, ymax = Inf, fill = eb_accent(2), alpha = 0.45) +
  geom_col(fill = eb_accent(1), width = 6) +
  geom_vline(xintercept = c(lost_status, last_onset), colour = eb_col$ink,
             linewidth = 0.5, linetype = "22") +
  annotate("label", x = lost_status, y = ymax * 0.92, hjust = 0, size = 3.2,
           label = "10 Nov 2025:\nelimination status lost",
           fill = eb_col$paper, linewidth = 0, lineheight = 0.95) +
  annotate("label", x = last_onset - 4, y = ymax * 0.62, hjust = 1, size = 3.2,
           label = "Week of 2 Aug 2026:\nlast outbreak-linked case",
           fill = eb_col$paper, linewidth = 0, lineheight = 0.95) +
  annotate("text", x = max(weekly$week_start) + 3.5, y = ymax * 0.30, hjust = 1, size = 2.9,
           label = "Recent weeks:\nmay still rise", lineheight = 0.95) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b\n%Y", expand = expansion(mult = 0.01)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "Cases per week",
       title = "Weekly measles cases in Canada, by week of rash onset",
       subtitle = "Confirmed and probable cases, January 2025 to the latest report",
       caption = "Data: Public Health Agency of Canada, measles and rubella monitoring. Analysis and chart: Emma Branch.") +
  theme_eb()

dir.create("figures", showWarnings = FALSE)
ggsave("figures/epicurve.png", p, width = 9, height = 5, dpi = 300, device = ragg::agg_png)
message("Saved figures/epicurve.png")
