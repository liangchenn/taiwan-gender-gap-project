#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-10-14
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



# Data --------------------------------------------------------------------

# 1. regression estimation data
REGRESSION_DATA_FILE <- "data/processed/full-regression-data.parquet"

# 2. func-type working status data
FUNC_TYPE_WORK_PATTERN_DATA_FILE <- "data/processed/district-functype-working-status/data-2024.csv"



# Main --------------------------------------------------------------------

raw_df <- read_parquet(REGRESSION_DATA_FILE) |> setDT()

func_type_work_data <- fread(FUNC_TYPE_WORK_PATTERN_DATA_FILE) |> rename(CITY = HOME_CITY) |> setDT()

merged_df <- merge.data.table(raw_df, func_type_work_data, by = c("CITY", "FUNC_TYPE"))


df <- as.data.table(merged_df)

df[, visits_per_day := n_visits / n_work_days]
df[, total_dots_per_visits := total_dots / n_visits]
df[, salary_per_visits := salary / n_visits]
df[, salary_per_dots := salary / total_dots]




# 1. visit per day ~ wday shifts ------------------------------------------


visit_per_day_model <- feols(
  c(visits_per_day, log(visits_per_day)) ~ wday_1_morning + wday_1_afternoon + wday_1_night +
    wday_2_morning + wday_2_afternoon + wday_2_night +
    wday_3_morning + wday_3_afternoon + wday_3_night +
    wday_4_morning + wday_4_afternoon + wday_4_night +
    wday_5_morning + wday_5_afternoon + wday_5_night +
    wday_6_morning + wday_6_afternoon + wday_6_night +
    wday_7_morning + wday_7_afternoon + wday_7_night | CITY,
  data = df, cluster = ~PRSN_ID
)

visit_per_day_model_func_type <- feols(
  c(visits_per_day, log(visits_per_day)) ~ wday_1_morning + wday_1_afternoon + wday_1_night +
    wday_2_morning + wday_2_afternoon + wday_2_night +
    wday_3_morning + wday_3_afternoon + wday_3_night +
    wday_4_morning + wday_4_afternoon + wday_4_night +
    wday_5_morning + wday_5_afternoon + wday_5_night +
    wday_6_morning + wday_6_afternoon + wday_6_night +
    wday_7_morning + wday_7_afternoon + wday_7_night | CITY + FUNC_TYPE,
  data = df, cluster = ~PRSN_ID
)

etable(visit_per_day_model, visit_per_day_model_func_type, tex = T, file = "results/temp-visit-per-day-eda.tex")



















