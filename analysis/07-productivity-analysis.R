#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-10-23
#' - last_modified_at:
#'   - 2024-10-16: add EDA
#'
#'
#' What does this file do?
#' =======================
#' - This script checks the productivity diff root causes
#'
#' What does this file take?
#' =========================
#' - 
#'
#'
#' What does this file output?
#' ======================================
#' - 
#'


# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)
library(fixest)



# Datasets ----------------------------------------------------------------

# 1. regression estimation data
REGRESSION_DATA_FILE <- "data/processed/full-regression-data.parquet"

# 2. func-type working status data
FUNC_TYPE_WORK_PATTERN_DATA_FILE <- "data/processed/district-functype-working-status/data-2024.csv"



# Main --------------------------------------------------------------------


raw_df <- read_parquet(REGRESSION_DATA_FILE) |> setDT()

func_type_work_data <- fread(FUNC_TYPE_WORK_PATTERN_DATA_FILE) |> rename(CITY = HOME_CITY) |> setDT()

merged_df <- merge.data.table(raw_df, func_type_work_data, by = c("CITY", "FUNC_TYPE"), all.x = T)


df <- as.data.table(merged_df)

df[, visits_per_day := n_visits / n_work_days]
df[, total_dots_per_visits := total_dots / n_visits]
df[, salary_per_visits := salary / n_visits]
df[, salary_per_dots := salary / total_dots]
df[, total_dots_per_day := total_dots / n_work_days]
df[, visits_per_day_male := visits_from_male / n_work_days]
df[, visits_per_day_female := visits_from_female / n_work_days]

mean(is.na(df$wday_1_afternoon))

# Female work in worse time -----------------------------------------------

subset_df <- df[!is.na(wday_1_afternoon)]

#NOTE: first I use the whole observations for estimations
raw_visit_per_day_minimal_model <- feols(
  c(visits_per_day, log(visits_per_day)) ~ is_not_male,
  data = df, cluster = ~PRSN_ID
)

raw_visit_per_day_basic_model <- feols(
  c(visits_per_day, log(visits_per_day)) ~ is_not_male | FUNC_TYPE,
  data = df, cluster = ~PRSN_ID
)

visit_per_day_minimal_model <- feols(
  c(visits_per_day, log(visits_per_day)) ~ is_not_male,
  data = subset_df, cluster = ~PRSN_ID
)

visit_per_day_basic_model <- feols(
  c(visits_per_day, log(visits_per_day)) ~ is_not_male | CITY,
  data = subset_df, cluster = ~PRSN_ID
)

visit_per_day_control_model <- feols(
  c(visits_per_day, log(visits_per_day)) ~ is_not_male + 
    wday_1_morning + wday_1_afternoon + wday_1_night +
    wday_2_morning + wday_2_afternoon + wday_2_night +
    wday_3_morning + wday_3_afternoon + wday_3_night +
    wday_4_morning + wday_4_afternoon + wday_4_night +
    wday_5_morning + wday_5_afternoon + wday_5_night +
    wday_6_morning + wday_6_afternoon + wday_6_night +
    wday_7_morning + wday_7_afternoon + wday_7_night | CITY,
  data = subset_df, cluster = ~PRSN_ID
)

etable(raw_visit_per_day_minimal_model, raw_visit_per_day_basic_model)
etable(raw_visit_per_day_minimal_model, raw_visit_per_day_basic_model, 
       tex = T, file = "results/20241023-eda/visit-shift-raw-model.tex"
)

etable(visit_per_day_minimal_model, visit_per_day_basic_model, visit_per_day_control_model)
etable(visit_per_day_minimal_model, visit_per_day_basic_model, visit_per_day_control_model,
       tex = T, file = "results/20241023-eda/visit-shift-clean-model.tex"
)



# Dots per visit and gender -----------------------------------------------

subset_df <- df[!is.na(avg_patients_age)]


raw_dot_per_visits_minimal_model <- feols(
  c(total_dots_per_visits, log(total_dots_per_visits)) ~ is_not_male,
  data = df, cluster = ~PRSN_ID
)

raw_dot_per_visits_basic_model <- feols(
  c(total_dots_per_visits, log(total_dots_per_visits)) ~ is_not_male | FUNC_TYPE,
  data = df, cluster = ~PRSN_ID
)


dot_per_visits_minimal_model <- feols(
  c(total_dots_per_visits, log(total_dots_per_visits)) ~ is_not_male,
  data = subset_df, cluster = ~PRSN_ID
)

dot_per_visits_basic_model <- feols(
  c(total_dots_per_visits, log(total_dots_per_visits)) ~ is_not_male | FUNC_TYPE,
  data = subset_df, cluster = ~PRSN_ID
)


dot_per_visits_control_model <- feols(
  c(total_dots_per_visits, log(total_dots_per_visits)) ~ is_not_male + avg_patients_age + patients_female_ratio | FUNC_TYPE,
  data = subset_df, cluster = ~PRSN_ID
)

etable(raw_dot_per_visits_minimal_model, raw_dot_per_visits_basic_model)
etable(
  raw_dot_per_visits_minimal_model, raw_dot_per_visits_basic_model,
  tex = T, file = "results/20241023-eda/dot-per-visits-raw-model.tex"
)

etable(dot_per_visits_minimal_model, dot_per_visits_basic_model, dot_per_visits_control_model)
etable(
  dot_per_visits_minimal_model, dot_per_visits_basic_model, dot_per_visits_control_model,
  tex = T, file = "results/20241023-eda/dot-per-visits-model.tex"
)

rm(list = ls()[ls() != "df"])


# Dot per day ~ Experience ------------------------------------------------
subset_data <- df[!is.na(n_years)]

raw_dot_per_day_minimal_model <- feols(
  c(total_dots_per_day, log(total_dots_per_day)) ~ is_not_male,
  data = df, cluster = ~PRSN_ID
)

raw_dot_per_day_basic_model <- feols(
  c(total_dots_per_day, log(total_dots_per_day)) ~ is_not_male | FUNC_TYPE,
  data = df, cluster = ~PRSN_ID
)

dot_per_day_minimal_model <- feols(
  c(total_dots_per_day, log(total_dots_per_day)) ~ is_not_male,
  data = subset_data, cluster = ~PRSN_ID
)

dot_per_day_basic_model <- feols(
  c(total_dots_per_day, log(total_dots_per_day)) ~ is_not_male | FUNC_TYPE,
  data = subset_data, cluster = ~PRSN_ID
)


dot_per_day_control_model <- feols(
  c(total_dots_per_day, log(total_dots_per_day)) ~ is_not_male + n_years | FUNC_TYPE,
  data = subset_data, cluster = ~PRSN_ID
)

dot_per_day_control2_model <- feols(
  c(total_dots_per_day, log(total_dots_per_day)) ~ is_not_male + n_years + log(cum_total_visits) | FUNC_TYPE,
  data = subset_data, cluster = ~PRSN_ID
)


etable(raw_dot_per_day_minimal_model, raw_dot_per_day_basic_model)
etable(raw_dot_per_day_minimal_model, raw_dot_per_day_basic_model, tex = T,
       file = "results/20241023-eda/dot-per-day-raw-model.tex")


etable(dot_per_day_minimal_model, dot_per_day_basic_model, dot_per_day_control_model, dot_per_day_control2_model)
etable(
  dot_per_day_minimal_model, dot_per_day_basic_model, dot_per_day_control_model, dot_per_day_control2_model,
  tex = T, file = "results/20241023-eda/dot-per-day-model.tex"
)
rm(list = ls()[ls() != "df"])



# Gender Preference: Are males go to male doctors? -------------------------
subset_data <- df[!is.na(visits_from_male)]

preference_basic_model <- feols(
  c(visits_from_male, visits_from_female, log(visits_from_male), log(visits_from_female)) ~ is_not_male,
  data = subset_data, cluster = ~PRSN_ID
)

preference_control_model <- feols(
  c(visits_from_male, visits_from_female, log(visits_from_male), log(visits_from_female)) ~ is_not_male | FUNC_TYPE,
  data = subset_data, cluster = ~PRSN_ID
)

etable(preference_basic_model, preference_control_model)
etable(preference_basic_model, preference_control_model, tex = T, file = "results/20241023-eda/gender-preference.tex")


# Gender Preference II: Are males go to male doctors? Use visits from gender per day -------------------------

subset_data <- df[!is.na(visits_from_male)]

preference_basic_model <- feols(
  c(visits_per_day_male, visits_per_day_female, log(visits_per_day_male), log(visits_per_day_female)) ~ is_not_male,
  data = subset_data, cluster = ~PRSN_ID
)

preference_control_model <- feols(
  c(visits_per_day_male, visits_per_day_female, log(visits_per_day_male), log(visits_per_day_female)) ~ is_not_male | FUNC_TYPE,
  data = subset_data, cluster = ~PRSN_ID
)

etable(preference_basic_model, preference_control_model)
etable(preference_basic_model, preference_control_model, tex = T, file = "results/20241023-eda/gender-preference.tex")



# Testing -----------------------------------------------------------------

















