# Industry Statistical Analytics & Predictive Intelligence System

PC25 R Language w/Lab, Week 17 Final Project, National Teachers College

## Purpose
Analyze NYC HPD 311 service requests created in 2023 to find where attention could help close more requests within 7 days.

## Team and contributions
| Member | Contribution |
|---|---|
| De Lara, Earl | report |
| Siguen, Jeremie Brandon | report |
| Timbol, Keith Gabrielle | data research |
| Ventucillo, Joshua Emmanuel | data research |

## Requirements
R (tested by the team on 4.6.2), Pandoc 2.8 or higher, and these packages:

    install.packages(c("readr", "ggplot2", "shiny", "rmarkdown", "knitr"))

## How to run (from the project root)
    source("04_Analysis_Pipeline.R")
    shiny::runApp("dashboard")
    rmarkdown::render("01_Project_Report.Rmd", output_file = "02_Project_Report.html")

The first run downloads the raw data (about 687,000 rows) if `data/raw/hpd_311_2023_raw.csv` is missing.

## Structure
- `R/`: scripts 00 to 07 (download, clean, EDA, inference, regression, classification, ANCOVA, time series)
- `data/processed/`: cleaned sample, daily counts, quality summary, data dictionary
- `outputs/`: tables and figures
- `dashboard/app.R`: Shiny dashboard

## Data source
NYC Open Data, 311 Service Requests: https://data.cityofnewyork.us/resource/erm2-nwe9
Public data, used under the NYC Open Data terms of use. Addresses and coordinates were not downloaded. `cleaned.csv` is a random sample of 50,000 closed requests (seed 2026).

## Limitations
- One year of data, so yearly seasonality cannot be estimated.
- Still-open requests are excluded, which may overstate on-time performance.
- Repeat complaints may not be independent.
- Results are associations, not proof of cause.
- A fresh download may differ if the source data has been updated.
