library(readxl)
library(dplyr)
library(stringr)

# Read data

# setwd(".../Review Level Data")
Data <- read_excel("Raw Data.xlsx", skip=1)

# Capture strange value to replace later
e <- Data$`Australia (n)`[13]

# Regex to make studies distinct and formatted equally (remove brackets, spaces and commas)
Data$`Study first author  (year)` <- gsub("\\s\\(([^)]+)\\)", " \\1", Data$`Study first author  (year)`)

# Categorise condition groups
Data$`Condition group of interest` <- replace(Data$`Condition group of interest`,
                                              !(Data$`Condition group of interest` %in% c("Cancer", "Organ_Failure", "Neurodegenerative_diseases")),
                                              "Other"
                                              )

# Convert to country to numeric
start <- match("Australia (n)", names(Data))
end   <- match("Other (n)", names(Data))
cols  <- names(Data)[seq(start, end)]

Data[cols] <- lapply(Data[cols], as.numeric)

# Format missing data
Data[Data == "n/r" |
     Data == "N/A" |
     Data == "nr" |
     Data == "NR"|
     Data == e
    ] <- NA

# fill in inception
Data$`start year`[is.na(Data$`start year`) & !is.na(Data$`finish year`)] <- "inception"
Data$`start year`[Data$`start year` == "inception"] <- 1950

# Regex to only include numbers
Data$`finish year` <- gsub("[^0-9]", "", Data$`finish year`)

#
Data$`Number of studies in the review`[Data$`Number of studies in the review`=="37 / 26"] <- 37
Data$`Number of studies in the review`[Data$`Number of studies in the review`=="103 studies with 161 unique models"] <- 103

# Convert setting and model/study count to numeric
start <- match("Home/Community", names(Data))
end   <- match("Disease specific", names(Data))
cols  <- names(Data)[seq(start, end)]

Data$Other[Data$Other == "Primary care = 17"] <- 17
Data[cols] <- lapply(Data[cols], as.numeric)

# format NAs as 0 for setting
start <- match("Home/Community", names(Data))
end   <- match("Other", names(Data))
cols  <- names(Data)[seq(start, end)]

Data[cols][is.na(Data[cols])] <- 0

# reformat sample sizes
range_regex <- "\\d[\\d,]*\\s*[–—-]+\\s*\\d[\\d,]*"
Data$`range of Sample sizes - all studies in the review` <- str_extract(Data$`range of Sample sizes - all studies in the review`, range_regex)
Data$`range of Sample sizes - all studies in the review` <- str_replace_all(Data$`range of Sample sizes - all studies in the review`, ",", "")


write.csv(Data, "Data Clean.csv")
