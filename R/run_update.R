# run_update.R
# Weekly update: download PHAC's latest data and rerun every analysis script in
# order, then write a short change report for the pull request. Used by the
# GitHub Action (.github/workflows/weekly-update.yml) and can be run locally:
#   Rscript R/run_update.R
# Raw data stay in data-raw/ (git-ignored). Only the rendered site, figures,
# and methods/update_log.csv (a one-line summary per update) are committed.

scripts <- c("R/01_download.R",      # PHAC files and archived copies
             "R/02_weekly.R",        # weekly national series, with checks
             "R/03_epicurve.R",      # epidemic curve
             "R/04_infographics.R",  # waffle, age bars, annual cases
             "R/05_denominators.R",  # Statistics Canada population and coverage
             "R/06_analysis.R",      # rates, rate ratios, vaccine effectiveness
             "R/07_rt_nowcast.R",    # Rt, reporting delay, nowcast
             "R/08_ribbon.R",        # the outbreak in one picture
             "R/09_hero_stripes.R")  # home page hero stripes
for (s in scripts) {
  message("---- ", s)
  source(s, local = new.env())
}

# ---- Change report ---------------------------------------------------------
suppressPackageStartupMessages(library(dplyr))
latest <- tail(sort(grep("/\\d{4}-\\d{2}-\\d{2}$", list.dirs("data-raw", recursive = FALSE), value = TRUE)), 1)
gv <- readr::read_csv(file.path(latest, "global_variables.csv"), show_col_types = FALSE)
gvar <- function(v) gv$Value[gv$`Variable name` == v]
weekly <- readr::read_csv("data-raw/derived/weekly_canada.csv", show_col_types = FALSE)

now <- tibble(phac_update = basename(latest),
              report_week = as.integer(gvar("report_week")),
              cases_2026 = as.integer(gvar("measles_annual_total")),
              cases_since_2025 = sum(weekly$cases),
              new_this_week = as.integer(gvar("measles_new_total")),
              active = as.integer(gvar("measles_active_total")))

log_file <- "methods/update_log.csv"
log <- if (file.exists(log_file)) readr::read_csv(log_file, show_col_types = FALSE,
                                                  col_types = readr::cols(phac_update = "c")) else now[0, ]
prev <- if (nrow(log)) tail(log, 1) else NULL
if (is.null(prev) || prev$phac_update != now$phac_update) log <- bind_rows(log, now)
readr::write_csv(log, log_file)

line <- function(label, a, b) sprintf("| %s | %s | %s |", label, ifelse(is.null(a), "", a), b)
report <- c(
  paste0("PHAC data update of ", now$phac_update, " (report week ", now$report_week, " of 2026)."),
  "",
  "| | Before | After |", "|---|---|---|",
  line("Cases in 2026", prev$cases_2026, now$cases_2026),
  line("Cases since January 2025", prev$cases_since_2025, now$cases_since_2025),
  line("New cases this week", prev$new_this_week, now$new_this_week),
  line("Active cases", prev$active, now$active),
  "",
  if (!is.null(prev) && prev$phac_update == now$phac_update)
    "PHAC has not published new data since the last update, so only date-based items (the clock and the timeline) changed.",
  "",
  "Check before merging: the epidemic curve, the Overview numbers, and whether PHAC's outbreak summary still gives week 31 of 2026 as the last outbreak-linked case. A new outbreak-linked case would mean updating the clock dates by hand.")
dir.create("data-raw", showWarnings = FALSE)
writeLines(report, "data-raw/change_report.md")
message("Update complete. Change report: data-raw/change_report.md")
