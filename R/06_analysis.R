# 06_analysis.R
# Analysis page, part 1. National figures only.
#  1. Age-specific incidence in 2025 (the only complete outbreak year), per
#     100,000 population, with exact Poisson 95% confidence intervals, and
#     rate ratios against adults aged 18 to 54 (Wald CIs on the log scale).
#  2. Vaccine effectiveness by the screening method (Farrington 1993):
#       VE = 1 - [PCV / (1 - PCV)] x [(1 - PPV) / PPV]
#     PCV = proportion of cases vaccinated (1 or more doses, known status only)
#     PPV = proportion of the population vaccinated. National coverage for all
#     ages is not available, so PPV is varied from 80% to 95% as a sensitivity
#     analysis. The 95% CI reflects uncertainty in PCV only (Wilson interval).
# Outputs: data-raw/derived/age_rates.csv, data-raw/derived/ve_sensitivity.csv,
#          figures/age_rates.png, figures/ve_sensitivity.png

suppressPackageStartupMessages(library(dplyr))
library(readr)
library(ggplot2)
source("R/theme_eb.R")
eb_use("canada-measles-clock")
ink <- eb_col$ink
credit <- "Data: Public Health Agency of Canada, measles and rubella monitoring;\nStatistics Canada, tables 17-10-0005-01 and 13-10-0870-01. Analysis and chart: Emma Branch."
latest <- tail(sort(grep("/\\d{4}-\\d{2}-\\d{2}$",
                         list.dirs("data-raw", recursive = FALSE), value = TRUE)), 1)

# ---- 1. Age-specific incidence, 2025 ----------------------------------------
age_levels <- c("<1 years", "1 to 4 years", "5 to 17 years", "18 to 54 years",
                "Born before 1970 (≥ 55 years)")
age_labels <- c("Under 1", "1 to 4", "5 to 17", "18 to 54", "55 and older")
demo25 <- read_csv("data-raw/archive-2025/demographics.csv", show_col_types = FALSE) |>
  mutate(count = as.numeric(count))
pop <- read_csv("data-raw/derived/population_age.csv", show_col_types = FALSE)

ref <- "18 to 54"
rates <- demo25 |>
  filter(case_characteristics == "Age group", category %in% age_levels) |>
  transmute(group = age_labels[match(category, age_levels)], cases = count) |>
  left_join(filter(pop, year == 2025) |> select(group, population), by = "group") |>
  mutate(rate = 1e5 * cases / population,
         rate_lcl = 1e5 * qchisq(0.025, 2 * cases) / 2 / population,
         rate_ucl = 1e5 * qchisq(0.975, 2 * (cases + 1)) / 2 / population)
r0 <- rates[rates$group == ref, ]
rates <- rates |>
  mutate(rr = rate / r0$rate,
         se = sqrt(1 / cases + 1 / r0$cases),
         rr_lcl = ifelse(group == ref, NA, exp(log(rr) - 1.96 * se)),
         rr_ucl = ifelse(group == ref, NA, exp(log(rr) + 1.96 * se)),
         group = factor(group, age_labels)) |>
  select(-se)
write_csv(rates, "data-raw/derived/age_rates.csv")

p1 <- ggplot(rates, aes(group, rate)) +
  geom_col(fill = eb_accent(1), colour = ink, linewidth = 0.7, width = 0.68) +
  geom_errorbar(aes(ymin = rate_lcl, ymax = rate_ucl), width = 0.18, linewidth = 0.6, colour = ink) +
  geom_text(aes(y = rate_ucl, label = sprintf("%.1f", rate)), vjust = -0.6, size = 3.6,
            family = .eb$sans_heavy) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = "Age group (years)", y = "Cases per 100,000",
       title = "Infants and young children had the highest rates in 2025",
       subtitle = "Measles cases per 100,000 population by age group, Canada, 2025, with 95% confidence intervals",
       caption = credit) +
  theme_eb()

# ---- 2. Vaccine effectiveness, screening method ----------------------------
vax <- bind_rows(demo25,
                 read_csv(file.path(latest, "demographics.csv"), show_col_types = FALSE) |>
                   mutate(count = as.numeric(count))) |>
  filter(case_characteristics == "Vaccination status") |>
  group_by(category) |> summarise(n = sum(count), .groups = "drop")
n_vax   <- sum(vax$n[vax$category %in% c("1 dose", "2 or more doses")])
n_known <- sum(vax$n[vax$category != "Unknown"])
wilson <- function(x, n, z = 1.96) {
  p <- x / n; d <- 1 + z^2 / n
  c(p, (p + z^2 / (2 * n) + c(-1, 1) * z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / d)
}
pcv <- wilson(n_vax, n_known)   # point, lower, upper
ve_fun <- function(pcv, ppv) 1 - (pcv / (1 - pcv)) * ((1 - ppv) / ppv)
ve <- tibble(ppv = seq(0.80, 0.95, by = 0.01)) |>
  mutate(ve = ve_fun(pcv[1], ppv),
         ve_lcl = ve_fun(pcv[3], ppv),   # higher PCV gives lower VE
         ve_ucl = ve_fun(pcv[2], ppv))
write_csv(ve, "data-raw/derived/ve_sensitivity.csv")

p2 <- ggplot(ve, aes(100 * ppv, 100 * ve)) +
  geom_ribbon(aes(ymin = 100 * ve_lcl, ymax = 100 * ve_ucl), fill = eb_accent(2), alpha = 0.6) +
  geom_line(colour = eb_accent(1), linewidth = 1.4) +
  scale_x_continuous(breaks = seq(80, 95, 5), labels = function(x) paste0(x, "%")) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(x = "Assumed share of the population vaccinated (1 or more doses)",
       y = "Estimated vaccine effectiveness",
       title = "Estimated vaccine effectiveness stays high across plausible coverage",
       subtitle = sprintf("Screening method, 2025 and 2026 cases with known vaccination status (n = %s). Shaded band: 95%% confidence interval.",
                          format(n_known, big.mark = ",")),
       caption = credit) +
  theme_eb()

save <- function(p, f, w, h) ggsave(file.path("figures", f), p, width = w, height = h,
                                    dpi = 300, device = ragg::agg_png)
save(p1, "age_rates.png", 9, 5)
save(p2, "ve_sensitivity.png", 9, 5)
print(rates); cat("PCV:", round(100 * pcv, 2), "\n"); print(ve[c(1, 6, 11, 16), ])
