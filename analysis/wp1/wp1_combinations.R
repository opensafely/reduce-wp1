# Import libraries
library(tidyverse)
library(lubridate)
library(arrow)
library(here)
library(reshape2)
library(dplyr)
library(fs)
library(gtsummary)
library(gt)

source(here::here("analysis", "wp1", "utilities", "other_functions.R"))

wp1_main <- read_csv(
  here::here("output", "wp1", "wp1_main.csv"),
  show_col_types = FALSE
)

for_combos <- wp1_main %>%
  mutate(

    # First HF diagnosis type
    # Same-day emergency and primary diagnoses classified
    # as emergency diagnoses

    hf_diag_short = case_when(
              ((!is.na(hf_diagnosis_emerg_date) & !is.na(hf_diagnosis_primary_date) &
                  (hf_diagnosis_emerg_date < hf_diagnosis_primary_date)) |
                 !is.na(hf_diagnosis_emerg_date) & is.na(hf_diagnosis_primary_date) |
                 (hf_diagnosis_emerg_date == hf_diagnosis_primary_date)) ~ "emerg",
              ((!is.na(hf_diagnosis_emerg_date) & !is.na(hf_diagnosis_primary_date) &
                  (hf_diagnosis_primary_date < hf_diagnosis_emerg_date)) |
                 is.na(hf_diagnosis_emerg_date) & !is.na(hf_diagnosis_primary_date)) ~ "primary",
              is.na(hf_diagnosis_emerg_date) & is.na(hf_diagnosis_primary_date) ~ "none"
            ),
  
         age_group2 = case_when(
          age_group == "45-54 years" | age_group == "55-64 years" ~ "45-64 years",
          age_group == "65-74 years" ~ "65-74 years",
          age_group == "75-84 years" ~ "75-84 years",
          age_group == ">=85 years" ~ "85+ years"
         ),
         
         eth_white = coalesce(ethnicity_cat == "White", FALSE),
         eth_nonwhite = coalesce(ethnicity_cat %in% c("Black","Asian","Mixed","Other"), FALSE),
         eth_black = coalesce(ethnicity_cat == "Black", FALSE),
         eth_asian = coalesce(ethnicity_cat == "Asian", FALSE),
         eth_mixed = coalesce(ethnicity_cat == "Mixed", FALSE),
         eth_other = coalesce(ethnicity_cat == "Other", FALSE),
         eth_missing = coalesce(ethnicity_cat == "Unknown", FALSE),
                  
         male = coalesce(sex == "male", FALSE), 
         
         smok_never = coalesce(smoking == "N", FALSE),
         smok_ever = coalesce(smoking == "E", FALSE),
         smok_curr = coalesce(smoking == "S", FALSE),
         ever_smoker = coalesce(smoking %in% c("S","E"), FALSE),
    
         imd_lowest = coalesce((imd_quintile == "1 (most deprived)"), FALSE),
         
         mltc = (rowSums(across(c(af, ckd, t2dm, obese, copd, hypertension, ihd))) >= 2)
         )

factors <- c("imd_lowest", 
             "rural", 
             "non_english_speaking", 
             "smi",
             "housebound_1yr",
             "substance_abuse_1yr",
             "learndis",
             "hypertension", 
             "ever_smoker",
             "af", "ihd", "ckd", "t2dm", "copd",
             "eth_nonwhite", 
             "obese")

factor_pairs <- combn(factors, 2, simplify = FALSE)

get_combos <- function(data, sex_filter, diag_type) {

  purrr::map_dfr(factor_pairs, function(pair) {

    data %>%
      filter(
        sex == sex_filter,
        if_all(all_of(pair), ~ .x == TRUE)
      ) %>%
      group_by(age_group2, sex) %>%
      summarise(
        pop = rounding(n()),
        pyears = rounding(sum(person_years, na.rm = TRUE)),
        numerator = rounding(sum(hf_diag_short == diag_type, 
                                 na.rm = TRUE)),
        .groups = "drop"
      ) %>%
    # filter(numerator > 100) %>%
      mutate(
        factor1 = pair[1],
        factor2 = pair[2],
        #factor_names = paste(pair, collapse = ", "),
        rate_pyears = numerator / pyears * 1000,
        rate_per_1000 = numerator / pop * 1000
      )
  })
}

combos_emerg_f <- get_combos(for_combos, "female", "emerg")
combos_emerg_m <- get_combos(for_combos, "male", "emerg")

combos_prim_f <- get_combos(for_combos, "female", "primary")
combos_prim_m <- get_combos(for_combos, "male", "primary")

combos_emerg <- rbind(combos_emerg_f, combos_emerg_m)
combos_primary <- rbind(combos_prim_f, combos_prim_m)

write.csv(combos_emerg, here::here("output", "wp1", "wp1_combos_emerg.csv"), row.names = FALSE)
write.csv(combos_primary, here::here("output", "wp1", "wp1_combos_primary.csv"), row.names = FALSE)
