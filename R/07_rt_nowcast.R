# 07_rt_nowcast.R
# Analysis page, part 2. National weekly counts only.
#
# 1. Time-varying reproduction number (Rt), using the method of Cori et al.
#    (2013), the method behind the EpiEstim package, written out here for
#    weekly data:
#      Lambda_t = sum_k I_{t-k} w_k   (infectiousness from earlier weeks)
#      R over a 2-week window ~ Gamma(shape = a + sum I, rate = 1/b + sum Lambda)
#    with prior a = 1, b = 5 (EpiEstim defaults). The serial interval is gamma
#    with mean 11.9 days and SD 2.6 days (household data summarized by
#    Vink et al. 2014), discretized into weeks.
#    Estimates are shown only when the window holds at least 12 cases.
#
# 2. Reporting delay and nowcast. Each archived copy of PHAC's weekly epidemic
#    curve (Internet Archive, Nov 2025 to Nov 2026) is compared with the latest
#    counts to estimate the share of a week's eventual cases already reported
#    d weeks after that week ends. The most recent weeks are then divided by
#    that share.
#
# Outputs: data-raw/derived/rt.csv, data-raw/derived/delay.csv,
#          data-raw/derived/nowcast.csv, figures/rt.png, figures/delay.png

suppressPackageStartupMessages(library(dplyr))
library(readr)
library(ggplot2)
source("R/theme_eb.R")
eb_use("canada-measles-clock")
ink <- eb_col$ink
credit <- "Data: Public Health Agency of Canada, measles and rubella monitoring. Analysis and chart: Emma Branch."

weekly <- read_csv("data-raw/derived/weekly_canada.csv", show_col_types = FALSE) |>
  arrange(week_start)

# ---- 1. Rt --------------------------------------------------------------------
si_mean <- 11.9; si_sd <- 2.6
shape <- (si_mean / si_sd)^2; rate <- si_mean / si_sd^2
# Probability that the serial interval falls k weeks later (k = 1, 2, 3, ...),
# using week bins centred on whole weeks
w <- diff(pgamma(c(3.5, 10.5, 17.5, 24.5, 31.5), shape, rate))
w <- w / sum(w)
I <- weekly$cases
Lambda <- sapply(seq_along(I), function(t)
  sum(sapply(seq_along(w), function(k) if (t - k >= 1) I[t - k] * w[k] else 0)))
a <- 1; b <- 5; win <- 2
rt <- lapply(seq(win + length(w), length(I)), function(t) {
  idx <- (t - win + 1):t
  sh <- a + sum(I[idx]); rt_rate <- 1 / b + sum(Lambda[idx])
  tibble(week_start = weekly$week_start[t], cases_window = sum(I[idx]),
         rt = sh / rt_rate, lcl = qgamma(0.025, sh, rt_rate), ucl = qgamma(0.975, sh, rt_rate))
}) |> bind_rows() |> filter(cases_window >= 12)
write_csv(rt, "data-raw/derived/rt.csv")

# Break the line where weeks are hidden for having too few cases
rt <- rt |> mutate(run = cumsum(c(1, diff(week_start) > 7)))
p_rt <- ggplot(rt, aes(week_start, rt, group = run)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = ink, linewidth = 0.6) +
  geom_ribbon(aes(ymin = lcl, ymax = ucl), fill = eb_accent(2), alpha = 0.6) +
  geom_line(colour = eb_accent(1), linewidth = 1.2) +
  annotate("label", x = max(rt$week_start) + 10, y = 1, label = "Rt = 1", hjust = 0,
           size = 3.2, fill = eb_col$paper, linewidth = 0) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b\n%Y", expand = expansion(add = c(10, 45))) +
  labs(x = NULL, y = "Reproduction number (Rt)",
       title = "Transmission fell below replacement in May 2025, then rose again in winter",
       subtitle = "Estimated reproduction number by week of rash onset, Canada, 2-week windows. Shaded band: 95% credible interval.\nWeeks with fewer than 12 cases in the window are not shown.",
       caption = credit) +
  theme_eb()

# ---- 2. Reporting delay -----------------------------------------------------
final_2025 <- read_csv("data-raw/archive-2025/figure2A-EpiCurvePT.csv", show_col_types = FALSE)
latest <- tail(sort(grep("/\\d{4}-\\d{2}-\\d{2}$", list.dirs("data-raw", recursive = FALSE), value = TRUE)), 1)
final_2026 <- read_csv(file.path(latest, "figure2A-EpiCurvePT.csv"), show_col_types = FALSE)
week1 <- c(`2025` = as.Date("2024-12-29"), `2026` = as.Date("2026-01-04"))
tidy_curve <- function(d, year) d |>
  filter(grepl("^\\d+$", `Epidemiological week of rash onset`)) |>
  transmute(week_start = week1[[as.character(year)]] +
              7 * (as.integer(`Epidemiological week of rash onset`) - 1),
            cases = coalesce(as.numeric(`01: Canada`), 0))
final_curve <- bind_rows(tidy_curve(final_2025, 2025), tidy_curve(final_2026, 2026)) |>
  rename(final = cases)

snaps <- list.files("data-raw/wayback", pattern = "\\.csv$", full.names = TRUE)
vint <- lapply(snaps, function(f) {
  when <- as.Date(substr(basename(f), 1, 8), "%Y%m%d")
  year <- if (when < as.Date("2026-01-15")) 2025 else 2026   # file switched years mid-January
  tidy_curve(read_csv(f, show_col_types = FALSE), year) |> mutate(snapshot = when)
}) |> bind_rows() |>
  mutate(delay = as.integer(floor((snapshot - (week_start + 6)) / 7))) |>
  filter(delay >= 0) |>
  inner_join(final_curve, by = "week_start") |>
  # Only weeks whose final count has had months to settle
  filter(week_start <= max(weekly$week_start) - 7 * 12, final > 0)

delay <- vint |> filter(delay <= 8) |>
  group_by(delay) |>
  summarise(reported = sum(cases), final_total = sum(final), weeks = n(),
            # spread across snapshots, as a rough range
            q10 = quantile(cases / final, 0.10), q90 = quantile(cases / final, 0.90),
            .groups = "drop") |>
  mutate(share = pmin(reported / final_total, 1))
write_csv(delay, "data-raw/derived/delay.csv")

report_date <- max(as.Date(substr(basename(snaps), 1, 8), "%Y%m%d"))   # info only
last_week_end <- max(weekly$week_start) + 6
now <- weekly |> tail(6) |>
  mutate(delay = as.integer(floor((as.Date(sub(".*/", "", latest)) - (week_start + 6)) / 7))) |>
  left_join(select(delay, delay, share), by = "delay") |>
  mutate(share = ifelse(is.na(share), 1, share), nowcast = cases / share)
write_csv(now, "data-raw/derived/nowcast.csv")

p_delay <- ggplot(delay, aes(delay, 100 * share)) +
  geom_col(fill = eb_accent(1), colour = ink, linewidth = 0.7, width = 0.7) +
  geom_text(aes(label = paste0(round(100 * share), "%")), vjust = -0.6, size = 3.6,
            family = .eb$sans_heavy) +
  scale_x_continuous(breaks = 0:8) +
  scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%")) +
  labs(x = "Weeks after the end of the rash-onset week", y = "Share of eventual cases reported",
       title = "Most cases appear in the data within three weeks",
       subtitle = "Share of each week's eventual case count already reported, from 50 archived copies of PHAC's weekly data, Nov 2025 to Nov 2026",
       caption = paste0(credit, "\nArchived copies: Internet Archive Wayback Machine.")) +
  theme_eb()

save <- function(p, f, w, h) ggsave(file.path("figures", f), p, width = w, height = h,
                                    dpi = 300, device = ragg::agg_png)
save(p_rt, "rt.png", 9, 5)
save(p_delay, "delay.png", 9, 5)
print(round(w, 3)); print(rt |> slice(c(1:3, which.max(rt)), n()), n = 10)
print(rt |> filter(ucl < 1) |> slice(1)); print(rt |> filter(lcl > 1) |> slice(n()))
print(delay); print(now)
