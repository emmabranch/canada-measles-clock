# site_numbers.R
# Shared numbers for the text pages (Methods, Limitations, Resources), read
# from the derived files the analysis scripts write, so the text updates
# whenever the analysis is re-run. National figures only.

suppressPackageStartupMessages(library(dplyr))
latest <- tail(sort(grep("/\\d{4}-\\d{2}-\\d{2}$", list.dirs("data-raw", recursive = FALSE), value = TRUE)), 1)
data_date <- as.Date(basename(latest))
fmt  <- function(x) format(x, big.mark = ",")
f1   <- function(x) formatC(x, format = "f", digits = 1)
dmy  <- function(d) paste(as.integer(format(d, "%d")), format(d, "%B %Y"))

weekly <- readr::read_csv("data-raw/derived/weekly_canada.csv", show_col_types = FALSE)
rates  <- readr::read_csv("data-raw/derived/age_rates.csv", show_col_types = FALSE)
ve     <- readr::read_csv("data-raw/derived/ve_sensitivity.csv", show_col_types = FALSE)
rt     <- readr::read_csv("data-raw/derived/rt.csv", show_col_types = FALSE)
delay  <- readr::read_csv("data-raw/derived/delay.csv", show_col_types = FALSE)
cov    <- readr::read_csv("data-raw/derived/coverage_measles.csv", show_col_types = FALSE)

demo <- bind_rows(readr::read_csv("data-raw/archive-2025/demographics.csv", show_col_types = FALSE) |> mutate(year = 2025),
                  readr::read_csv(file.path(latest, "demographics.csv"), show_col_types = FALSE) |> mutate(year = 2026)) |>
  mutate(count = as.numeric(count))
get_n <- function(char, cat = NULL, yr = c(2025, 2026)) {
  d <- filter(demo, case_characteristics == char, year %in% yr)
  if (!is.null(cat)) d <- filter(d, category %in% cat)
  sum(d$count)
}

n_all      <- sum(weekly$cases)
n_2025     <- get_n("Total number of cases", yr = 2025)
n_2026     <- get_n("Total number of cases", yr = 2026)
n_unvax    <- get_n("Vaccination status", "Unvaccinated")
n_vstatus  <- get_n("Vaccination status") - get_n("Vaccination status", "Unknown")
pct_unvax  <- round(100 * n_unvax / n_vstatus)
n_hosp     <- get_n("Hospitalizations", "All")
n_death    <- get_n("Deaths", "All")
n_import   <- get_n("Exposure source", "Exposed outside of Canada")
peak       <- slice_max(weekly, cases, n = 1)
n_snaps    <- length(list.files("data-raw/wayback", pattern = "\\.csv$"))
cov21      <- filter(cov, survey_year == max(survey_year))
first_below <- rt |> filter(ucl < 1) |> slice(1)
r_age <- function(g) rates[rates$group == g, ]
v_at  <- function(p) ve[abs(ve$ppv - p) < 1e-9, ]
