library(readxl)
library(dplyr)
library(tidyr)

# load data
raw_data <- read_excel("Raw Data.xlsx", skip = 2, sheet = 2)

# Remove unnecessary columns and rename
selection <- c(
  model = "Model",
  study_type = "Type of study",
  author = "Study Author",
  year = "Study Year",
  country = "Country",
  condition_group = "Condition Group of Interest",
  condition = "Specific Condition",
  setting = "Healthcare Setting",
  n = "Number of patients",
  timing = "Timing",
  age = "Age (mean +-sd)",
  female = "% female",
  AUC = "Discrimination (AUC/c-index)",
  lower_ci = "Confidence interval (lower)",
  upper_ci = "Confidence interval (upper)"
)

eol_data <- select(eol_data, all_of(selection))

eol_data[c("n", "female", "AUC")] <- lapply(eol_data[c("n", "female", "AUC")], as.numeric)

# fix ages

eol_data <- eol_data %>%
  extract(
    age,
    into = c("mean_age", "sd_age"),
    regex = "^\\s*([0-9]+\\.?[0-9]*)\\s*\\(\\s*([0-9]+\\.?[0-9]*)\\s*\\)\\s*$",
    convert = TRUE,
    remove = FALSE
  )
