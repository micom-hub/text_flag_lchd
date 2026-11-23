library(tidyverse)
library(readxl)

me_data <- read.csv('data/suicide_data_ME_2024_2026_MISUPPORT.csv')
synthetic_EMS_data <- read_xlsx("data/Biospatial Synthetic Data.xlsx")
msss2024 <- read.csv('data/Cases 2024.csv')
msss2025 <- read.csv('data/Cases 2025.csv')
msss2026 <- read.csv('data/Cases 2026.csv')

msss2024["year"] <- rep("2024", nrow(msss2024))
msss2025["year"] <- rep("2025", nrow(msss2025))
msss2026["year"] <- rep("2026", nrow(msss2026))

merged_msss_data <- msss2024 %>%
  bind_rows(msss2025) %>%
  bind_rows(msss2026)
