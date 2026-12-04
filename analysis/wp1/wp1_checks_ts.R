# Import libraries #
library('tidyverse')
library('lubridate')
library('arrow')
library('here')
library('reshape2')
library('dplyr')
library('fs')

dir_create(here::here("output", "wp1"), recurse = TRUE)
source(here::here("analysis", "wp1", "utilities", "checks.R"))
source(here::here("analysis", "wp1", "utilities", "other_functions.R"))

# run checks of data
run_wp1_checks(here::here("output", "wp1","wp1_ts_2019.csv.gz"), "ts", 2019)

run_wp1_checks(here::here("output", "wp1","wp1_ts_2020.csv.gz"), "ts", 2020)

run_wp1_checks(here::here("output", "wp1","wp1_ts_2021.csv.gz"), "ts", 2021)

run_wp1_checks(here::here("output", "wp1","wp1_ts_2022.csv.gz"), "ts", 2022)

run_wp1_checks(here::here("output", "wp1","wp1_ts_2023.csv.gz"), "ts", 2023)

run_wp1_checks(here::here("output", "wp1","wp1_ts_2024.csv.gz"), "ts", 2024)

run_wp1_checks(here::here("output", "wp1","wp1_ts_2025.csv.gz"), "ts", 2025)
