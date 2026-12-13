# 05_denominators.R
# Denominators for the Analysis page, both from Statistics Canada under the
# Statistics Canada Open Licence:
#   Table 17-10-0005-01  Population estimates on July 1, by age and gender
#   Table 13-10-0870-01  Vaccine coverage estimates for recommended vaccines in
#                        children (Childhood National Immunization Coverage Survey)
# Only national (Canada) rows are kept. Raw zips go in data-raw/statcan/.
# Outputs:
#   data-raw/derived/population_age.csv  Canada, 2025 and 2026, PHAC age groups
#   data-raw/derived/coverage_measles.csv  Canada, measles, by survey year and age

suppressPackageStartupMessages(library(dplyr))
library(readr)

dir.create("data-raw/statcan", recursive = TRUE, showWarnings = FALSE)
dir.create("data-raw/derived", showWarnings = FALSE)

get_table <- function(pid) {
  zip <- file.path("data-raw/statcan", paste0(pid, "-eng.zip"))
  download.file(paste0("https://www150.statcan.gc.ca/n1/tbl/csv/", pid, "-eng.zip"),
                zip, mode = "wb", quiet = TRUE)
  unzip(zip, files = paste0(pid, ".csv"), exdir = "data-raw/statcan", overwrite = TRUE)
  read_csv(file.path("data-raw/statcan", paste0(pid, ".csv")), show_col_types = FALSE)
}

# ---- Population by single year of age, grouped to PHAC's age groups --------
pop_raw <- get_table("17100005")
pop <- pop_raw |>
  filter(GEO == "Canada", Gender == "Total - gender", REF_DATE %in% c(2025, 2026),
         grepl("^\\d+ years?$|^100 years and older$", `Age group`)) |>
  mutate(age = as.integer(sub(" .*", "", `Age group`)),
         group = cut(age, c(-Inf, 0, 4, 17, 54, Inf),
                     labels = c("Under 1", "1 to 4", "5 to 17", "18 to 54", "55 and older"))) |>
  group_by(year = REF_DATE, group) |>
  summarise(population = sum(VALUE), .groups = "drop")

# Check: the age groups add up to StatCan's all-ages total for each year
totals <- pop_raw |> filter(GEO == "Canada", Gender == "Total - gender",
                            REF_DATE %in% c(2025, 2026), `Age group` == "All ages")
sums <- pop |> group_by(year) |> summarise(n = sum(population))
stopifnot(identical(sums$n, totals$VALUE[match(sums$year, totals$REF_DATE)]))
write_csv(pop, "data-raw/derived/population_age.csv")

# ---- Measles vaccine coverage, Canada ---------------------------------------
# Dose definitions (verify against the CNICS reports): 2-year-olds are
# measured for one dose and 7-year-olds for two doses.
cov <- get_table("13100870") |>
  filter(GEO == "Canada", `Antigen or vaccine` == "Measles", grepl("^Total", Sex), !is.na(VALUE)) |>
  mutate(age = sub("Recommended vaccines for (\\d+)-year-old children", "\\1", `Target population`),
         stat = recode(Characteristics,
                       "Percentage vaccinated" = "pct",
                       "Low 95% confidence interval, percentage vaccinated" = "lcl",
                       "High 95% confidence interval, percentage vaccinated" = "ucl")) |>
  select(survey_year = REF_DATE, age, stat, VALUE) |>
  tidyr::pivot_wider(names_from = stat, values_from = VALUE) |>
  arrange(survey_year, as.integer(age))
write_csv(cov, "data-raw/derived/coverage_measles.csv")

print(pop, n = 20); print(cov, n = 30)
