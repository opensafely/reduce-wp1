
# Import libraries #
library('tidyverse')
library('lubridate')
library('arrow')
library('here')
library('reshape2')
library('dplyr')
library('fs')
library('tidyverse')

dir_create(here::here("output", "wp1"), recurse = TRUE)
source(here::here("analysis", "wp1", "utilities", "other_functions.R"))
source(here::here("analysis", "wp1", "utilities", "cleaning.R"))

####

wp1_prev_ts <- map_dfr(2019:2025, function(yr) {
  
  read_csv(
    here::here("output", "wp1", "merged", paste0("wp1_ts_merged_", yr, ".csv.gz")),
    show_col_types = FALSE
  ) %>%
    clean.prev.fn(as.Date(paste0(yr, "-02-01")), 1) %>%
    select(patient_id, hf_prevalent, hf_exclude_date,
           year, age_group, sex) %>%
    group_by(year, age_group, sex) %>%
    summarise(
      hf_prevalent = rounding(sum(hf_prevalent == TRUE, na.rm = TRUE)),
      pop = rounding(n()),
      .groups = "drop"
    ) %>%
    mutate(hf_prevalent_1000 = hf_prevalent / pop * 1000)
  
}
) %>%
  arrange(year, age_group, sex)


write.csv(wp1_prev_ts, here::here("output", "wp1", "wp1_prev_ts.csv"), row.names = FALSE)
