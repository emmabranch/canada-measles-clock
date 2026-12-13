# 02_weekly.R
# Builds the national weekly series of measles cases by week of rash onset,
# 2025 to the latest report, from the PHAC files saved by 01_download.R.
#
# Only the "Canada" column is used. Provincial and territorial columns are
# dropped, so no province is shown on its own.
#
# Output: data-raw/derived/weekly_canada.csv (git-ignored, because the
# Health Infobase data may not be redistributed for commercial purposes).

suppressPackageStartupMessages(library(dplyr))
library(readr)

# Most recent weekly download (folders are named by PHAC's update date)
latest <- sort(list.dirs("data-raw", recursive = FALSE, full.names = TRUE))
latest <- latest[grepl("/\\d{4}-\\d{2}-\\d{2}$", latest)]
latest <- tail(latest, 1)

# Report week of the latest download, for flagging recent, incomplete weeks
gv <- read_csv(file.path(latest, "global_variables.csv"), show_col_types = FALSE)
report_week <- as.integer(gv$Value[gv$`Variable name` == "report_week"])

# Read one PHAC weekly file and keep the national column.
# week_start: the Sunday that begins epidemiological week 1 of that year.
read_weekly <- function(path, year, week1_start) {
  read_csv(path, show_col_types = FALSE, col_types = cols(.default = "c")) |>
    rename(week = 1) |>
    filter(week != "TOTAL") |>
    transmute(year = year,
              week = as.integer(week),
              cases = as.integer(`01: Canada`),
              week_start = as.Date(week1_start) + 7 * (week - 1))
}

weekly <- bind_rows(
  # 2025 epidemiological week 1: 29 December 2024 to 4 January 2025 (53 weeks)
  read_weekly("data-raw/archive-2025/figure2A-EpiCurvePT.csv", 2025, "2024-12-29"),
  # 2026 epidemiological week 1: 4 to 10 January 2026
  read_weekly(file.path(latest, "figure2A-EpiCurvePT.csv"), 2026, "2026-01-04")
) |>
  # Future weeks of the current year are blank in the PHAC file
  filter(!(year == 2026 & week > report_week)) |>
  mutate(cases = coalesce(cases, 0L),
         # The last four weeks are likely to rise as late reports arrive
         recent = year == 2026 & week > report_week - 4)

# Check: the national totals match PHAC's published annual totals
stopifnot(sum(weekly$cases[weekly$year == 2025]) == 5462,
          sum(weekly$cases[weekly$year == 2026]) ==
            as.integer(gv$Value[gv$`Variable name` == "measles_annual_total"]))

dir.create("data-raw/derived", showWarnings = FALSE)
write_csv(weekly, "data-raw/derived/weekly_canada.csv")
message("Weekly series: ", nrow(weekly), " weeks, ", sum(weekly$cases), " cases, to 2026 week ", report_week)
