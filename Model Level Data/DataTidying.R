library(readxl)
library(dplyr)
library(tidyr)
library(stringr)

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
  upper_ci = "Confidence interval (upper)",
  no_items = "Number of items in model"
)

eol_data <- select(raw_data, all_of(selection))

eol_data[c("n", "female", "AUC")] <- lapply(eol_data[c("n", "female", "AUC")], as.numeric)

# separate mean and sd for age

eol_data <- eol_data %>%
  tidyr::extract(
    age,
    into = c("mean_age", "sd_age"),
    regex = "^\\s*([0-9]+\\.?[0-9]*)\\s*\\(\\s*([0-9]+\\.?[0-9]*)\\s*\\)\\s*$",
    convert = TRUE,
    remove = FALSE
  )

# Convert timeframes to days

eol_data <- eol_data %>%
  mutate(
    timing_days = case_when(
      str_detect(timing, "day")   ~ as.numeric(str_extract(timing, "\\d+\\.?\\d*")),
      str_detect(timing, "week")  ~ as.numeric(str_extract(timing, "\\d+\\.?\\d*")) * 7,
      str_detect(timing, "month") ~ as.numeric(str_extract(timing, "\\d+\\.?\\d*")) * 30,
      str_detect(timing, "year")  ~ as.numeric(str_extract(timing, "\\d+\\.?\\d*")) * 365,
      TRUE ~ NA_real_
    )
  )

# clean setting variable

unique(eol_data$setting)

eol_data <- eol_data %>%
  mutate(setting = case_match(setting,
                          "Palliative Care Unit" ~ "Specialist Palliative Care",
                          "hospice" ~ "Specialist Palliative Care",
                          "Hospice" ~ "Specialist Palliative Care",
                          "Hospital palliative care team" ~ "Specialist Palliative Care",
                          "Palliative care unit" ~ "Specialist Palliative Care",
                          "nr" ~ NA,
                          "Palliative and Home based palliative units" ~ "Specialist Palliative Care",
                          "Palliative care team" ~ "Specialist Palliative Care",
                          "PCU and hospice" ~ "Specialist Palliative Care",
                          "PCU inpatient" ~ "Specialist Palliative Care",
                          "Home palliative care" ~ "Specialist Palliative Care",
                          "Palliative care units, hospital based palliative care teams and home based palliative care services" ~ "Specialist Palliative Care",
                          "Cancer Centre (Specialist Palliative Care)" ~ "Specialist Palliative Care",
                          "Hospital, ambulatory, palliative care and palliative medical oncology" ~ "Specialist Palliative Care",
                          .default = setting
  ))

eol_data <- eol_data[eol_data$timing != "In-Hospital" & eol_data$timing != "In-hospital",]

eol_data$study_type[eol_data$study_type == "Internal validation"] <- "Internal Validation"

write.csv(eol_data, "data_cleaned.csv")
