# Initialize processes for the repository, loading packages and data

# Load Packages

packages <-
  c(
    "tidyverse",
    "readxl"
  )

if (length(setdiff(packages, rownames(installed.packages()))) > 0) {
  install.packages(setdiff(packages, rownames(installed.packages())))
}
invisible(lapply(packages, library, character.only = T))
rm(packages)

# Read data
data_dir <- file.path(getwd(), "data")
synth_biospat <- read_excel(file.path(
  data_dir,
  "Biospatial Synthetic Data.xlsx"
))

# Build mdss synthetic columns based on Lynn's description of their contents
n_rows <- 100
mdss_synth_cols <- read_csv(file.path(data_dir, "mdss_synth.csv"))

gender <- c("M", "F")
gender <- sample(gender, size = n_rows, replace = T)
