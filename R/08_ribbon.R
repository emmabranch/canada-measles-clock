# 08_ribbon.R
# "The outbreak in one picture" for the Overview page: the weekly epidemic
# curve as a silhouette from October 2024 to the 12-month mark in August 2027,
# with key dates as flash-style banners. Weekly counts start in January 2025
# (PHAC's weekly file does not cover 2024), so October to December 2024 is
# shown as a gap. National figures only.
# Output: figures/ribbon.png

suppressPackageStartupMessages(library(dplyr))
library(readr)
library(ggplot2)
source("R/theme_eb.R")
eb_use("canada-measles-clock")
ink <- eb_col$ink; paper <- eb_col$paper

weekly <- read_csv("data-raw/derived/weekly_canada.csv", show_col_types = FALSE)
latest <- tail(sort(grep("/\\d{4}-\\d{2}-\\d{2}$", list.dirs("data-raw", recursive = FALSE), value = TRUE)), 1)
as_of  <- as.Date(basename(latest))   # date of the PHAC data
today  <- Sys.Date()                  # date the chart was made, for the clock
peak   <- slice_max(weekly, cases, n = 1)

start  <- as.Date("2024-10-01"); mark <- as.Date("2027-08-08"); clock0 <- as.Date("2026-08-08")
ymax   <- max(weekly$cases)

# Key dates. y is the banner height; fill picks the banner colour.
events <- tribble(
  ~date,                ~y,          ~label,                                   ~fill,    ~hj,
  as.Date("2024-10-15"), 0.55 * ymax, "Oct 2024\noutbreak begins",             "orchid", 0.1,
  peak$week_start,       1.13 * ymax, paste0("Apr 2025\nbusiest week: ", peak$cases, " cases"), "orchid", 0.5,
  as.Date("2025-11-10"), 0.78 * ymax, "10 Nov 2025\nelimination status lost",  "orchid", 0.5,
  as.Date("2026-08-05"), 0.55 * ymax, "Aug 2026\nlast outbreak-linked case",   "mint",   0.5,
  as.Date("2026-10-15"), 0.30 * ymax, "Oct 2026\noutbreak declared over",      "mint",   0.5,
  mark,                  0.55 * ymax, "8 Aug 2027\n12-month mark",              "mint",   0.5
)
fills <- c(orchid = eb_accent(3), mint = eb_accent(2))

p <- ggplot() +
  # The 12-month clock period, and how far through it we are
  annotate("rect", xmin = clock0, xmax = mark, ymin = 0, ymax = 0.12 * ymax,
           fill = "#FFFFFF", colour = ink, linewidth = 0.8) +
  annotate("rect", xmin = clock0, xmax = min(today, mark), ymin = 0, ymax = 0.12 * ymax,
           fill = eb_accent(2), colour = ink, linewidth = 0.8) +
  annotate("text", x = today + (mark - today) / 2, y = 0.06 * ymax, label = "THE 12-MONTH CLOCK",
           family = .eb$mono, size = 3, colour = ink) +
  # No weekly data before January 2025
  annotate("segment", x = start, xend = min(weekly$week_start), y = 0, yend = 0,
           linetype = "dotted", colour = ink, linewidth = 0.8) +
  annotate("text", x = start + 28, y = 0.07 * ymax, label = "weekly counts\nnot available", hjust = 0,
           family = .eb$mono, size = 2.6, colour = eb_col$muted, lineheight = 0.9) +
  # Epidemic curve silhouette
  geom_area(data = weekly, aes(week_start, cases), fill = eb_accent(1), colour = ink,
            linewidth = 0.8, outline.type = "upper") +
  # Banners: leader line, then a boxed label
  geom_segment(data = events, aes(x = date, xend = date, y = 0, yend = y),
               colour = ink, linewidth = 0.5) +
  geom_label(data = events, aes(date, y, label = label, fill = fill, hjust = hj),
             family = .eb$sans_heavy, size = 3.1, lineheight = 0.95, colour = ink,
             label.padding = unit(5, "pt"), label.r = unit(0, "pt"), linewidth = 0.7) +
  scale_fill_manual(values = fills, guide = "none") +
  annotate("point", x = today, y = 0.12 * ymax, shape = 25, size = 3.2, fill = ink) +
  annotate("text", x = today, y = 0.19 * ymax, label = "today", family = .eb$mono, size = 2.8) +
  geom_hline(yintercept = 0, colour = ink, linewidth = 1) +
  scale_x_date(limits = c(start - 10, mark + 60), date_breaks = "6 months", date_labels = "%b %Y",
               expand = expansion(0)) +
  scale_y_continuous(limits = c(0, 1.28 * ymax), expand = expansion(0)) +
  labs(x = NULL, y = NULL,
       title = "The outbreak in one picture",
       subtitle = paste0("Weekly measles cases in Canada by week of rash onset (purple), and the 12 months Canada must go without an outbreak-linked case.\nCase data as of ",
                         as.integer(format(as_of, "%d")), " ", format(as_of, "%B %Y"), "."),
       caption = "Data: Public Health Agency of Canada, measles and rubella monitoring. Analysis and chart: Emma Branch.") +
  theme_eb(grid = "none") +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), axis.line.x = element_blank())

ggsave("figures/ribbon.png", p, width = 12, height = 4.8, dpi = 300, device = ragg::agg_png)
message("Saved figures/ribbon.png")
