# 01_download.R
# Downloads the current PHAC Health Infobase measles and rubella CSV files
# (the files behind https://health-infobase.canada.ca/measles-rubella/) into
# data-raw/, which is git-ignored. Each run is saved in a dated folder named
# after PHAC's own update stamp, so weekly versions can be compared later.
#
# Licence: Canada.ca terms and conditions (non-commercial reuse). Raw files
# are not redistributed; see .gitignore.

base_url <- "https://health-infobase.canada.ca/src/data/measles-rubella/"

files <- c(
  "figure2A-EpiCurvePT.csv",       # weekly cases by rash-onset week and province or territory
  "figure3-epi-curve-yearly.csv",  # annual confirmed and probable cases, 1998 onward
  "demographics.csv",              # case characteristics (age, sex, exposure, vaccination, genotype)
  "global_variables.csv",          # headline numbers and report week
  "outbreaks.csv",                 # outbreak summaries
  "geographic_distribution.csv",   # cases and last onset week by province or territory
  "updateDate.csv"                 # PHAC's data update timestamp
)

# Use PHAC's update timestamp to name the folder, so a rerun in the same
# week overwrites rather than duplicates.
stamp <- readLines(paste0(base_url, "updateDate.csv"), warn = FALSE)[1]
stamp_date <- substr(stamp, 1, 10)
out_dir <- file.path("data-raw", stamp_date)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

for (f in files) {
  download.file(paste0(base_url, f), file.path(out_dir, f), quiet = TRUE, mode = "wb")
}

# The 2025 weekly file is archived and no longer changes, so it is saved once.
# (There is no weekly archive for 2024: cases from October to December 2024
# appear only in the annual totals.)
arch_dir <- file.path("data-raw", "archive-2025")
dir.create(arch_dir, recursive = TRUE, showWarnings = FALSE)
for (f in c("figure2A-EpiCurvePT.csv", "demographics.csv")) {
  if (!file.exists(file.path(arch_dir, f)))
    download.file(paste0(base_url, "archive/2025/", f),
                  file.path(arch_dir, f), quiet = TRUE, mode = "wb")
}

message("Saved ", length(files), " files to ", out_dir)

# ---- Archived copies of the weekly file, for the reporting-delay analysis ----
# The Internet Archive's Wayback Machine has saved PHAC's weekly epidemic curve
# file many times since November 2025. The CDX index lists every distinct copy;
# each one not already in data-raw/wayback/ is downloaded once, with a pause
# between requests to be polite to the archive.
wb_dir <- file.path("data-raw", "wayback")
dir.create(wb_dir, recursive = TRUE, showWarnings = FALSE)
target <- paste0("health-infobase.canada.ca/src/data/measles-rubella/figure2A-EpiCurvePT.csv")
cdx <- tryCatch(
  readLines(paste0("https://web.archive.org/cdx/search/cdx?url=", target,
                   "&filter=statuscode:200&collapse=digest&fl=timestamp"), warn = FALSE),
  error = function(e) { message("Wayback index not reachable: ", conditionMessage(e)); character(0) })
new_ts <- setdiff(cdx, sub("\\.csv$", "", list.files(wb_dir)))
for (ts in new_ts) {
  ok <- tryCatch({
    download.file(paste0("https://web.archive.org/web/", ts, "id_/https://", target),
                  file.path(wb_dir, paste0(ts, ".csv")), quiet = TRUE, mode = "wb")
    TRUE
  }, error = function(e) FALSE)
  if (!ok) message("Could not fetch archived copy ", ts)
  Sys.sleep(1)
}
message("Archived copies: ", length(list.files(wb_dir)), " (", length(new_ts), " new)")
