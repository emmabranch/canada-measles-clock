# 04_infographics.R
# Three infographics for the Outbreak page, from PHAC's case characteristics
# (2025 archive and the current 2026 file) and annual totals:
#   figures/waffle_vaccination.png  100 squares by vaccination status, 2025 and 2026
#   figures/age_counts.png          cases by age group, 2025 and 2026
#   figures/annual_cases.png        annual cases, 1998 to 2026
# Only national figures are used.

suppressPackageStartupMessages(library(dplyr))
library(readr)
library(ggplot2)
source("R/theme_eb.R")
eb_use("canada-measles-clock")

latest <- tail(sort(grep("/\\d{4}-\\d{2}-\\d{2}$",
                         list.dirs("data-raw", recursive = FALSE), value = TRUE)), 1)

# Case characteristics for both years, stacked
read_demo <- function(path, year) {
  read_csv(path, show_col_types = FALSE) |>
    transmute(year = year, characteristic = case_characteristics,
              category, count = as.numeric(count))
}
demo <- bind_rows(read_demo("data-raw/archive-2025/demographics.csv", 2025),
                  read_demo(file.path(latest, "demographics.csv"), 2026))
pick <- function(char) demo |> filter(characteristic == char) |>
  group_by(category) |> summarise(count = sum(count), .groups = "drop")

credit <- "Data: Public Health Agency of Canada, measles and rubella monitoring. Analysis and chart: Emma Branch."
ink <- eb_col$ink

# ---- 1. Waffle: 100 people with measles, by vaccination status ------------
vax_levels <- c("Unvaccinated", "1 dose", "2 or more doses", "Unknown")
vax_cols   <- c("Unvaccinated" = eb_accent(1), "1 dose" = eb_accent(3),
                "2 or more doses" = eb_accent(2), "Unknown" = "#FFFFFF")
vax <- pick("Vaccination status") |>
  mutate(category = factor(category, vax_levels)) |> arrange(category) |>
  mutate(pct = 100 * count / sum(count))
# Largest-remainder rounding, so the squares add up to exactly 100
vax$squares <- floor(vax$pct)
short <- 100 - sum(vax$squares)
vax$squares[order(vax$pct - floor(vax$pct), decreasing = TRUE)[seq_len(short)]] <-
  vax$squares[order(vax$pct - floor(vax$pct), decreasing = TRUE)[seq_len(short)]] + 1
stopifnot(sum(vax$squares) == 100)

waffle <- tibble(status = rep(vax$category, vax$squares)) |>
  mutate(i = row_number() - 1, x = i %% 20, y = -(i %/% 20))
vax_lab <- vax |> mutate(lab = paste0(category, ": ", squares))

p1 <- ggplot(waffle, aes(x, y, fill = status)) +
  geom_tile(width = 0.82, height = 0.82, colour = ink, linewidth = 0.7) +
  scale_fill_manual(values = vax_cols, breaks = vax_levels,
                    labels = setNames(vax_lab$lab, vax_lab$category), name = NULL) +
  coord_equal() +
  labs(title = "If 100 people had measles in this outbreak",
       subtitle = paste0("Vaccination status of ", format(sum(vax$count), big.mark = ","),
                         " cases, 2025 and 2026, scaled to 100 people"),
       caption = credit) +
  theme_eb(grid = "none") +
  theme(axis.text = element_blank(), axis.title = element_blank(),
        axis.line.x = element_blank(), axis.ticks.x = element_blank(),
        legend.key.size = unit(14, "pt"))

# ---- 2. Cases by age group -------------------------------------------------
age_levels <- c("<1 years", "1 to 4 years", "5 to 17 years", "18 to 54 years",
                "Born before 1970 (≥ 55 years)")
age_labels <- c("Under 1", "1 to 4", "5 to 17", "18 to 54", "55 and older")
age <- pick("Age group") |> filter(category %in% age_levels) |>
  mutate(group = factor(age_labels[match(category, age_levels)], age_labels))
n_unknown_age <- sum(pick("Age group")$count[pick("Age group")$category == "Unknown"])

p2 <- ggplot(age, aes(group, count)) +
  geom_col(fill = eb_accent(1), colour = ink, linewidth = 0.7, width = 0.72) +
  geom_text(aes(label = format(count, big.mark = ",")), vjust = -0.5, size = 3.6,
            family = .eb$sans_heavy) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12)), labels = scales::comma) +
  labs(x = "Age group (years)", y = "Cases",
       title = "Most cases were in children and teenagers",
       subtitle = paste0("Cases by age group, 2025 and 2026 combined (", n_unknown_age,
                         " cases with unknown age not shown). Rates per 100,000 are on the Analysis page."),
       caption = credit) +
  theme_eb()

# ---- 3. Annual cases, 1998 to 2026 ----------------------------------------
yr <- read_csv(file.path(latest, "figure3-epi-curve-yearly.csv"), show_col_types = FALSE) |>
  filter(grepl("^\\d{4}$", Year)) |>
  transmute(year = as.integer(Year),
            type = ifelse(grepl("probable", Category), "Probable", "Confirmed"),
            cases = as.numeric(Value))
prior_max <- yr |> filter(year < 2025) |> group_by(year) |> summarise(n = sum(cases)) |>
  slice_max(n, n = 1)
tot <- yr |> group_by(year) |> summarise(n = sum(cases))

p3 <- ggplot(yr, aes(year, cases, fill = factor(type, c("Probable", "Confirmed")))) +
  geom_col(colour = ink, linewidth = 0.4, width = 0.8) +
  scale_fill_manual(values = c(Confirmed = eb_accent(1), Probable = eb_accent(3)), name = NULL,
                    breaks = c("Confirmed", "Probable")) +
  annotate("text", x = 2025, y = tot$n[tot$year == 2025], vjust = -0.5, size = 3.6,
           family = .eb$sans_heavy, label = format(tot$n[tot$year == 2025], big.mark = ",")) +
  annotate("text", x = 2026.5, y = tot$n[tot$year == 2026], hjust = 0, vjust = 0, size = 3.2,
           label = paste0(format(tot$n[tot$year == 2026], big.mark = ","), "\nso far"), lineheight = 0.95) +
  annotate("text", x = prior_max$year, y = prior_max$n, vjust = -0.6, size = 3.1,
           label = paste0(prior_max$year, ": ", prior_max$n, ",\nthe most in any year before 2025"),
           lineheight = 0.95) +
  scale_x_continuous(breaks = seq(1998, 2026, 4), expand = expansion(add = c(0.6, 2.2))) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)), labels = scales::comma) +
  labs(x = NULL, y = "Cases",
       title = "Thirty years of measles in Canada",
       subtitle = "Reported measles cases per year, 1998 to 2026 (2026 to the latest report). Probable cases appear in the annual counts from 2025.",
       caption = credit) +
  theme_eb()

dir.create("figures", showWarnings = FALSE)
save <- function(p, f, w, h) ggsave(file.path("figures", f), p, width = w, height = h,
                                    dpi = 300, device = ragg::agg_png)
save(p1, "waffle_vaccination.png", 9, 4.2)
save(p2, "age_counts.png", 9, 5)
save(p3, "annual_cases.png", 9, 5)
message("Saved three infographics to figures/")
print(vax); print(age); print(prior_max)
