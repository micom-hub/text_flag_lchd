# MI-Support MSSS Explorer

Stage 1 Shiny application for Livingston County surveillance record review.

## Scope

Implemented:
- MSSS CSV, XLSX, and XLS upload.
- Excel worksheet selection.
- Source column mapping.
- Data validation and standardization.
- Source-record provenance.
- Spreadsheet-style exploration.
- Full-record inspection.

Not yet implemented:
- Medical examiner or EMS integration.
- Person/event linkage.
- Narrative relevance rules.
- Record exclusions.
- Index-case similarity.
- Investigation cohorts or exports.
- Automated Quarto reporting.

## Requirements

Use a current supported R release.

Install dependencies from the repository root:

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