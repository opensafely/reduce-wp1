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
      !is.na(hf_diagnosis_emerg_date) &
        (
          is.na(hf_diagnosis_primary_date) |
          hf_diagnosis_emerg_date <= hf_diagnosis_primary_date
        ) ~ "emerg",

      !is.na(hf_diagnosis_primary_date) ~ "primary",

      TRUE ~ "none"
    ),

    # Age groups

    age_group2 = case_when(
      age_group %in% c("45-54 years", "55-64 years") ~ "45-64 years",
      age_group == "65-74 years" ~ "65-74 years",
      age_group == "75-84 years" ~ "75-84 years",
      age_group == ">=85 years" ~ "85+ years"
    ),

    # Ethnicity

    eth_white = coalesce(ethnicity_cat == "White", FALSE),

    eth_nonwhite = coalesce(
      ethnicity_cat %in% c("Black", "Asian", "Mixed", "Other"),
      FALSE
    ),

    eth_black = coalesce(ethnicity_cat == "Black", FALSE),
    eth_asian = coalesce(ethnicity_cat == "Asian", FALSE),
    eth_mixed = coalesce(ethnicity_cat == "Mixed", FALSE),
    eth_other = coalesce(ethnicity_cat == "Other", FALSE),
    eth_missing = coalesce(ethnicity_cat == "Unknown", FALSE),

    # Sex
    male = coalesce(sex == "male", FALSE),

    # Smoking status
    smok_never = coalesce(smoking == "N", FALSE),
    smok_ever = coalesce(smoking == "E", FALSE),
    smok_curr = coalesce(smoking == "S", FALSE),

    # Deprivation
    imd_lowest = coalesce(
      imd_quintile == "1 (most deprived)",
      FALSE
    ),

    # Multiple long-term conditions
    mltc = rowSums(
      across(c(af, ckd, t2dm, obese, copd, hypertension, ihd)), na.rm = TRUE
    ) >= 2
  )


# Define factors for combination analysis
factors <- c(
  "imd_lowest",
  "rural",
  "non_english_speaking",
  "smi",
  "substance_abuse_1yr",
  "learndis",
  "hypertension",
  "af",
  "ihd",
  "ckd",
  "t2dm",
  "copd",
  "eth_nonwhite",
  "obese"
)


# Maximum number of factors in each combination
max_factors <- 4

# Minimum number of HF diagnoses
# Combinations must have MORE than this number of events
min_events <- 99

# Include overall age-sex-specific reference population
include_reference <- TRUE


# Check that all selected factors exist
stopifnot(all(factors %in% names(for_combos)))

# Check that selected factors are binary
stopifnot(
  all(
    vapply(
      for_combos[factors],
      function(x) all(is.na(x) | x %in% c(TRUE, FALSE)),
      logical(1)
    )
  )
)


# Generate overlapping combinations
stopifnot(
  max_factors >= 1,
  max_factors <= length(factors)
)

factor_combinations <- unlist(
  lapply(seq_len(max_factors), function(k) {

    combn(
      factors,
      k,
      simplify = FALSE
    )

  }),
  recursive = FALSE
)

# Add overall reference population
if (include_reference) {

  factor_combinations <- c(
    list(character(0)),
    factor_combinations
  )

}

# Number of combinations to be analysed
message(
  "Number of combinations: ",
  length(factor_combinations)
)

# Function to calculate overlapping combination statistics
calculate_overlapping_combos <- function(data, combination) {

  # Retain individuals with ALL selected factors.
  # Additional risk factors are permitted.
  if (length(combination) > 0) {

    data <- data %>%
      filter(
        if_all(all_of(combination), ~ .x == TRUE)
      )

  }

  # Calculate population, person-years and HF diagnoses
  data %>%
    group_by(age_group2, sex) %>%
    summarise(

      pop = n(),

      pyears = sum(
        person_years,
        na.rm = TRUE
      ),

      numerator_emerg = sum(
        hf_diag_short == "emerg",
        na.rm = TRUE
      ),

      numerator_primary = sum(
        hf_diag_short == "primary",
        na.rm = TRUE
      ),

      .groups = "drop"
    ) %>%
    mutate(

      factor_names = if (length(combination) == 0) {
        "Overall population"
      } else {
        paste(combination, collapse = ", ")
      },

      n_factors = length(combination)

    )
}

combos_all <- map_dfr(
  factor_combinations,
  ~ calculate_overlapping_combos(for_combos, .x)
)


# Reshape data and calculate incidence rates
combos_all <- combos_all %>%

  # Separate emergency and primary HF diagnoses
  pivot_longer(
    cols = c(numerator_emerg, numerator_primary),
    names_to = "diagnosis_type",
    names_prefix = "numerator_",
    values_to = "numerator"
  ) %>%

  # Apply statistical disclosure control rounding
  mutate(
    across(
      c(pop, pyears, numerator),
      rounding
    )
  ) %>%

  # Apply minimum event threshold to rounded numerator
  filter(numerator > min_events) %>%

  # Calculate rates using rounded values
  mutate(

    # Incidence rate per 1,000 person-years

    rate_ptime = if_else(
      pyears > 0,
      numerator / pyears * 1000,
      NA_real_
    ),

    # Crude number of events per 1,000 individuals

    rate_per_1000 = if_else(
      pop > 0,
      numerator / pop * 1000,
      NA_real_
    )

  ) %>%

  # Reorder columns
  select(
    age_group2,
    sex,
    diagnosis_type,
    factor_names,
    n_factors,
    pop,
    pyears,
    numerator,
    rate_ptime,
    rate_per_1000
  ) %>%

  # Order by descending incidence rate
  arrange(
    sex,
    age_group2,
    diagnosis_type,
    desc(rate_ptime)
  )


# Separate by sex and HF diagnosis type

# Emergency HF diagnoses: females
combos_emerg_f <- combos_all %>%
  filter(
    sex == "female",
    diagnosis_type == "emerg"
  )

# Emergency HF diagnoses: males
combos_emerg_m <- combos_all %>%
  filter(
    sex == "male",
    diagnosis_type == "emerg"
  )

# Primary HF diagnoses: females
combos_prim_f <- combos_all %>%
  filter(
    sex == "female",
    diagnosis_type == "primary"
  )

# Primary HF diagnoses: males
combos_prim_m <- combos_all %>%
  filter(
    sex == "male",
    diagnosis_type == "primary"
  )


write.csv(
  combos_emerg_f,
  here::here("output", "wp1", "wp1_combos_emerg_f.csv"),
  row.names = FALSE
)

write.csv(
  combos_prim_f,
  here::here("output", "wp1", "wp1_combos_prim_f.csv"),
  row.names = FALSE
)

write.csv(
  combos_emerg_m,
  here::here("output", "wp1", "wp1_combos_emerg_m.csv"),
  row.names = FALSE
)

write.csv(
  combos_prim_m,
  here::here("output", "wp1", "wp1_combos_prim_m.csv"),
  row.names = FALSE
)

# Export combined dataset

write.csv(
  combos_all,
  here::here("output", "wp1", "wp1_combos_all.csv"),
  row.names = FALSE
)