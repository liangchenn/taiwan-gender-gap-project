#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-06-28
#' - last_modified_at: 
#'    - 
#'
#'
#' What does this file do?
#' =======================
#' - Re-do the summary statistics and regressions in analysis/00-...R, 01-...R
#'
#'
#' What does this file take?
#' =========================
#' - new estimation data (western, main func type) in `data/processed/yearly-work-salary-western-main-func-type/`
#' 
#'
#' What does this file output?
#' ======================================
#' - nothing




# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)

library(fixest)
library(xtable)

# Functions ---------------------------------------------------------------






# Main --------------------------------------------------------------------


# Descriptive Statistics --------------------------------------------------



# (0) load and write data for later use 

# main annual monthly working data
# estimation_data_files <- list.files(
#   "data/processed/yearly-work-salary-western-main-func/",
#   pattern = "*.parquet", full.names = T
# ) %>% tail(5)
# 
# data_list <- lapply(estimation_data_files, read_parquet)
# 
# df <- rbindlist(data_list)
# 
# uniqueN(df$PRSN_ID)
# 
# 
# # experience data
# experience_data <- open_dataset("data/processed/cumulative-work-experience-data-2000-2020.parquet") %>%
#   select(year, PRSN_ID, cum_log_total_dots, cum_total_visits, n_years) %>%
#   filter(year > 2000) %>%
#   filter(!is.na(n_years)) %>%
#   collect()
# setDT(experience_data)
# 
# # merge 2 data sets
# merged_df <- df %>%
#   merge.data.table(experience_data, by = c("year", "PRSN_ID"), all.x = F, all.y = F)
# 
# 
# uniqueN(df$PRSN_ID)
# uniqueN(merged_df$PRSN_ID)
# 
# uniqueN(merged_df$PRSN_ID) / uniqueN(df$PRSN_ID)
# 
# 
# arrow::write_parquet(df, "data/estimation/western-main-func-type-2016-2020.parquet")
# arrow::write_parquet(merged_df, "data/estimation/western-main-func-type-with-exp-2016-2020.parquet")


# (1) Descriptive Summary Statistics

source("src/summary-statistics.R")


df <- arrow::read_parquet("data/estimation/western-main-func-type-with-exp-2016-2020.parquet")


df[, gender := fifelse(ID_S == 1, "Male", "Female")]
df[, age := as.integer(lubridate::time_length(current_year - birth_year, unit = 'year'))]
df[, roc := fifelse(ID_ROC == 0, 1, 0)]
df[, cohort_year := fifelse(month(birth_year) >= 9, year(birth_year) + 1, year(birth_year))]


# restricted_df <- df[(age >= 18) & (age <= 65)][cohort_year >= 1976]
restricted_df <- df[(age >= 18) & (age <= 65)][cohort_year >= 1976]



basic_summary_overall <- generate_basic_sample_summary(df)

basic_summary_restricted <- generate_basic_sample_summary(restricted_df)


write.csv(basic_summary_overall, "results/summary/overall-sample-basic-summary-with-work-exp-western-main.csv")
write.csv(basic_summary_restricted, "results/summary/age-18-65-sample-basic-summary-with-work-exp-western-main.csv")



# Regressions --------------------------------------------------------------


# estimation data
raw_df <- arrow::read_parquet("data/estimation/western-main-func-type-with-exp-2016-2020.parquet")

raw_df[, gender := fifelse(ID_S == 1, "Male", "Female")]
raw_df[, age := as.integer(lubridate::time_length(current_year - birth_year, unit = 'year'))]
raw_df[, roc := fifelse(ID_ROC == 0, 1, 0)]




est_data <- copy(raw_df)[
  , `:=`(
    is_not_male = fifelse(ID_S == 1, 0, 1),
    is_not_taiwanese = fifelse(ID_ROC == 0, 0, 1),
    age = as.integer(age),
    cohort_year = fifelse(month(birth_year) >= 9, year(birth_year) + 1, year(birth_year))
  )
][age %in% 18:65][!is.na(ID_STATUS)][cohort_year >= 1976]



# # minimal regression ----------------------------------------------------

minimal_regression <- feols(
  salary ~ is_not_male,
  data = est_data
)

minimal_hosp_fe_regression <- feols(
  salary ~ is_not_male | HOSP_ID,
  data = est_data
)


minimal_fe_regression <- feols(
  salary ~ is_not_male | HOSP_ID + FUNC_TYPE,
  data = est_data
)

basic_regression_raw <- feols(
  salary ~ is_not_male + age + age**2 | HOSP_ID + FUNC_TYPE,
  data = est_data,
  cluster = ~HOSP_ID + FUNC_TYPE
)

basic_age_fe_regression_raw <- feols(
  salary ~ is_not_male | age + HOSP_ID + FUNC_TYPE,
  data = est_data,
  cluster = ~HOSP_ID + FUNC_TYPE
)


all_fe_regression <- feols(
  salary ~ is_not_male | age + HOSP_ID + FUNC_TYPE + year,
  data = est_data,
  cluster = ~HOSP_ID + FUNC_TYPE + year
)

etable(minimal_regression, minimal_hosp_fe_regression, minimal_fe_regression, basic_regression_raw, basic_age_fe_regression_raw, all_fe_regression)




# # work/time regression --------------------------------------------------

time_regression_raw <- feols(
  salary ~ is_not_male + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_weekend_work_days+1) + log(cum_total_visits) + n_years | HOSP_ID + FUNC_TYPE + age,
  data = est_data,
  cluster = ~HOSP_ID + FUNC_TYPE
)

productivity_regression_raw <- feols(
  salary ~ is_not_male + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_weekend_work_days+1) + log(cum_total_visits)+ n_years + total_dots + total_dots**2 | HOSP_ID + FUNC_TYPE + age,
  data = est_data,
  cluster = ~HOSP_ID + FUNC_TYPE
)


esttable(
  time_regression_raw,
  productivity_regression_raw
)


# Testing -----------------------------------------------------------------



