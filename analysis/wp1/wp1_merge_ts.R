
# Import libraries #
library('tidyverse')
library('lubridate')
library('arrow')
library('here')
library('reshape2')
library('dplyr')
library('fs')


dir_create(here::here("output", "wp1", "merged"), recurse = TRUE)
source(here::here("analysis", "wp1", "utilities", "other_functions.R"))
source(here::here("analysis", "wp1", "utilities", "cleaning.R"))
source(here::here("analysis", "wp1", "utilities", "checks.R"))

####

wp1_common <- read_csv(here::here("output","dataset_wp1_common.csv.gz"))

# Data files for time series analysis
for (yr in 2019:2025) {

  wp1 <- merge.fn(yr) %>%
    mutate(year = yr)

  write.csv(
    wp1,
    here::here("output", "wp1", "merged", 
               paste0("wp1_ts_merged_", yr, ".csv.gz")),
    row.names = FALSE
  )
}
