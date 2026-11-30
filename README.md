# MI-Support MSSS Explorer

Stage 1 Shiny application for Livingston County surveillance record review.

## Scope

Implemented:
- MSSS csv/excel upload dialog
- specifications for excel worksheet page (if multiple)
- Spreadsheet-style exploration.
- Detailed record inspection view
- Shell of cohort builder
- Index case selector
- Optional ME / EMS data upload dialog

Not yet implemented:
- Person/event linkage by joining datastreams together 
- "Relevance" filters 
- Textual filters to display hits for words + surrounding context
- Record exclusion filters
- Index-case similarity features
- Investigation cohorts features

## Requirements


Install the following packages:

```r
install.packages(c(
  "shiny",
  "bslib",
  "DT",
  "dplyr",
  "purrr",
  "tibble",
  "stringr",
  "readr",
  "readxl",
  "lubridate",
  "digest",
  "testthat",
  "renv"
))