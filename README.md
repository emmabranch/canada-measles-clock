# Measles in Canada

Anatomy of an outbreak, and the 12-month clock. An analysis of Public Health Agency of Canada measles surveillance data: how the outbreak that began in October 2024 grew and ended, who it affected and at what rates, and how long until Canada can show 12 months without an outbreak-linked case and apply to regain measles elimination status.

[![Weekly data update](https://github.com/emmabranch/canada-measles-clock/actions/workflows/weekly-update.yml/badge.svg)](https://github.com/emmabranch/canada-measles-clock/actions/workflows/weekly-update.yml)

**Live site:** https://emmabranch.github.io/canada-measles-clock/ · **More projects:** [github.com/emmabranch](https://github.com/emmabranch)

![Plague doctor motif](images/motif.svg)

> This is a personal project. It is not affiliated with or endorsed by the Public Health Agency of Canada or the Pan American Health Organization. Nothing here is medical advice.

## What it does

- Downloads PHAC's weekly measles counts by week of rash onset, annual totals from 1998, and case characteristics for 2025 and 2026, using national figures only.
- Draws the epidemic curve, the vaccination status of cases (as 100 people), cases by age group, and 30 years of annual counts.
- Estimates age-specific incidence per 100,000 in 2025, with exact Poisson 95% confidence intervals and rate ratios compared with adults aged 18 to 54, using Statistics Canada population estimates.
- Estimates vaccine effectiveness by the screening method as a sensitivity analysis across 80% to 95% population coverage, because no national all-ages coverage estimate exists.
- Estimates the time-varying reproduction number (Rt) with the method of Cori and colleagues, written out for weekly data.
- Measures reporting delay from archived copies of PHAC's weekly file (Internet Archive Wayback Machine) and nowcasts the most recent weeks.
- Runs a live countdown to the 12-month mark (8 August 2027) and a "How far does measles get?" simulation for the public, a Reed-Frost model with a vaccine coverage slider.
- Updates weekly with a GitHub Action that opens a pull request for review.

## Data and licences

| Source | Use | Licence or terms |
|---|---|---|
| Public Health Agency of Canada, [Measles and rubella weekly monitoring report](https://health-infobase.canada.ca/measles-rubella/) (Health Infobase) | Weekly, annual, and case characteristic counts | [Canada.ca terms and conditions](https://www.canada.ca/en/transparency/terms.html). Not redistributed: downloaded at build time into `data-raw/`, which is excluded from Git. The site shows analysis only. |
| Internet Archive Wayback Machine, archived copies of PHAC's weekly file | Reporting delay | As above; not redistributed. |
| Statistics Canada, tables 17-10-0005-01 and 13-10-0870-01 | Population by age, childhood measles vaccine coverage | [Statistics Canada Open Licence](https://www.statcan.gc.ca/en/reference/licence) |

- **Code:** MIT licence (see [`LICENSE`](LICENSE)).
- **Text and charts:** CC BY 4.0, credit Emma Branch. The underlying case data belong to the Public Health Agency of Canada.
- **Fonts in `fonts/`:** Bricolage Grotesque and Space Mono, SIL Open Font Licence (licence files included).

## How to reproduce

Requires R (4.3 or later) with dplyr, tidyr, readr, ggplot2, ragg, systemfonts, scales, knitr, and rmarkdown (listed in `DESCRIPTION`; `renv.lock` records the versions used locally), and Quarto.

In Terminal, from the project folder:

```bash
Rscript R/run_update.R   # downloads the data and runs R/01_download.R to R/09_hero_stripes.R in order
quarto render
```

Downloads go to `data-raw/` (excluded from Git). The weekly GitHub Action (`.github/workflows/weekly-update.yml`) does the same every Tuesday and opens a pull request with a short change report. A one-line summary of each update is kept in `methods/update_log.csv`.

## Limitations

- Reported cases undercount infections, and the latest weeks are incomplete.
- Weekly counts start in January 2025, although the outbreak began in October 2024.
- PHAC publishes case characteristics as separate national totals, so vaccination status cannot be split by age.
- National vaccine coverage is known only for young children (latest survey 2021), so vaccine effectiveness is shown as a sensitivity analysis, and is probably overestimated.
- Rt uses a published serial interval and treats imported cases (about 2%) as local.
- The 12-month mark is necessary but not sufficient to regain elimination status.

The full list is on the site's [Limitations](https://emmabranch.github.io/canada-measles-clock/limitations.html) page.

## About me

I'm Emma Branch, an epidemiologist and data analyst in British Columbia, and a PhD candidate in Population and Public Health at the University of British Columbia. I've spent about 10 years working with health research data, including registry analytics, REDCap database design, data governance, and performance measurement. I mostly work in R, SAS, and SQL, and build reports and tools with Quarto, Shiny, leaflet, and Power BI. Lately I've been applying the same habits to environmental and ocean data, mostly because I like maps and fish.

[More projects](https://github.com/emmabranch) · [LinkedIn](https://www.linkedin.com/in/embranch/) · emma.branch@gmail.com
