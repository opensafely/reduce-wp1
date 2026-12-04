# Import libraries #
library('tidyverse')
library('lubridate')
library('arrow')
library('here')
library('reshape2')
library('dplyr')
library('fs')
library('gtsummary')
library('gt')


## Custom functions
source(here::here("analysis", "wp1", "utilities", "other_functions.R"))

wp1_main <- read_csv(here::here("output","wp1","wp1_main.csv"), show_col_types = FALSE)

for_combos <- wp1_main %>%
#  filter(hf_diagnosis_type == "Emergency diagnosis") %>%
  mutate(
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
          age_group == "85+ years" ~ "85+ years"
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
         
         imd_lowest = coalesce((imd_quintile == "1 (most deprived)"), FALSE),
         
         mltc = (rowSums(across(c(af, ckd, t2dm, obese, copd, hypertension, ihd))) >= 2)
         )
#copd <- for_combos %>% subset(copd == TRUE)

factors <- c("imd_lowest", 
             "rural", 
             "non_english_speaking", 
             "smi",
             "substance_abuse_1yr",
             "learndis",
             "hypertension", 
             "af", "ihd", "ckd", "t2dm", "copd",
             "eth_nonwhite", 
             "obese")

combos_emerg_f <- for_combos %>%
  filter(sex == "female") %>%
  group_by(age_group2,  across(all_of(factors))) %>%
  summarise(pop = rounding(n()),
            pyears =  rounding(sum(person_years, na.rm = TRUE)), 
            numerator = rounding(sum(hf_diag_short == "emerg", na.rm = TRUE)),
            .groups = "drop") %>% 
  filter(numerator > 100) %>%
  rowwise() %>%
  mutate(
    factor_names = paste(
      factors[which(unlist(pick(all_of(factors))) %in% TRUE)],
      collapse = ", "
    )
  ) %>%
  ungroup() %>%
  mutate(
  rate_ptime = numerator / pyears * 1000,
  rate_per_1000 = numerator / pop * 1000
  ) 
  
combos_emerg_m <- for_combos %>%
  filter(sex == "male") %>%
  group_by(age_group2, sex, across(all_of(factors))) %>%
  summarise(pop = rounding(n()),
            pyears =  rounding(sum(person_years, na.rm = TRUE)), 
            numerator = rounding(sum(hf_diag_short == "emerg", na.rm = TRUE)),
            .groups = "drop") %>% 
  filter(numerator > 100) %>%
  rowwise() %>%
  mutate(
    factor_names = paste(
      factors[which(unlist(pick(all_of(factors))) %in% TRUE)],
      collapse = ", "
    )
  ) %>%
  ungroup() %>%
  mutate(
  rate_ptime = numerator / pyears * 1000,
  rate_per_1000 = numerator / pop * 1000
  ) 

combos_prim_f <- for_combos %>%
  filter(sex == "female") %>%
  group_by(age_group2, sex, across(all_of(factors))) %>%
  summarise(pop = rounding(n()),
            pyears =  rounding(sum(person_years, na.rm = TRUE)), 
            numerator = rounding(sum(hf_diag_short == "prim", na.rm = TRUE)),
            .groups = "drop") %>% 
  filter(numerator > 100) %>%
  rowwise() %>%
  mutate(
    factor_names = paste(
      factors[which(unlist(pick(all_of(factors))) %in% TRUE)],
      collapse = ", "
    )
  ) %>%
  ungroup() %>%
  mutate(
  rate_ptime = numerator / pyears * 1000,
  rate_per_1000 = numerator / pop * 1000
  ) 

combos_prim_m <- for_combos %>%
  filter(sex == "male") %>%
  group_by(age_group2, sex, across(all_of(factors))) %>%
  summarise(pop = rounding(n()),
            pyears =  rounding(sum(person_years, na.rm = TRUE)), 
            numerator = rounding(sum(hf_diag_short == "prim", na.rm = TRUE)),
            .groups = "drop") %>% 
  filter(numerator > 100) %>%
  rowwise() %>%
  mutate(
    factor_names = paste(
      factors[which(unlist(pick(all_of(factors))) %in% TRUE)],
      collapse = ", "
    )
  ) %>%
  ungroup() %>%
  mutate(
    rate_ptime = numerator / pyears * 1000,
    rate_per_1000 = numerator / pop * 1000
  ) 

write.csv(combos_emerg_f, here::here("output", "wp1", "wp1_combos_emerg_f.csv"), row.names = FALSE)
write.csv(combos_prim_f, here::here("output", "wp1", "wp1_combos_prim_f.csv"), row.names = FALSE)
write.csv(combos_emerg_m, here::here("output", "wp1", "wp1_combos_emerg_m.csv"), row.names = FALSE)
write.csv(combos_prim_m, here::here("output", "wp1", "wp1_combos_prim_m.csv"), row.names = FALSE)

