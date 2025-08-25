#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-11-18
#' - last_modified_at:
#'   - 2024-12-25: use new visit level residual data
#'
#'
#' What does this file do?
#' =======================
#' - Examine the residual dots per visit ~ pat characteristics
#'
#' What does this file take?
#' =========================
#' - full regression data `data/processed/full-regression-data.parquet`
#' - pat visit level aggregation data `data/processed/visit-level/....parquet`
#'
#'
#' What does this file output?
#' ======================================
#' - 


# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)
library(fixest)



# Datasets ----------------------------------------------------------------

# 1. regression estimation data
REGRESSION_DATA_FILE <- "data/processed/full-regression-data.parquet"

# 2. func-type working status data
# PAT_DATA_FILE <- "data/processed/visit-level/patient-visit-level-data.parquet"

PAT_DATA_FILE <- "data/processed/new-visit-level/patient-visit-level-data.parquet"


# Main --------------------------------------------------------------------

# 0. create merged data set
#FIXME: check the n_visit difference btw these 2 data sets
est_data <- open_dataset(REGRESSION_DATA_FILE)
pat_data <- open_dataset(PAT_DATA_FILE)

merged_df <- est_data |>
  left_join(pat_data, by = c("year", "month", "FUNC_TYPE", "PRSN_ID")) |>
  collect() |>
  setDT()

# check the missing ratio: ~0.9%
mean(is.na(merged_df$total_dots_residuals))

# 1. appending vars for regressions
df <- copy(merged_df)

df[, visits_per_day := n_visits / n_work_days]
df[, total_dots_per_visits := total_dots / n_visits]
df[, salary_per_visits := salary / n_visits]
df[, salary_per_dots := salary / total_dots]
df[, total_dots_per_day := total_dots / n_work_days]
df[, visits_per_day_male := visits_from_male / n_work_days]
df[, visits_per_day_female := visits_from_female / n_work_days]

df[, total_dots_residuals_per_visits := total_dots_residuals / n_visits]
df[, total_func_dots_residuals_per_visits := total_func_dots_residuals / n_visits]



# 2. regression

subset_df <- df[!is.na(total_dots_residuals)]

# dot_per_visits_minimal_model <- feols(
#   c(total_dots_per_visits, log(total_dots_per_visits), total_dots_residuals_per_visits) ~ is_not_male,
#   data = subset_df, cluster = ~PRSN_ID
# )
# 
# dot_per_visits_basic_model <- feols(
#   c(total_dots_per_visits, log(total_dots_per_visits), total_dots_residuals_per_visits) ~ is_not_male | FUNC_TYPE,
#   data = subset_df, cluster = ~PRSN_ID
# )
# 
# 
# dot_per_visits_control_model <- feols(
#   c(total_dots_per_visits, log(total_dots_per_visits), total_dots_residuals_per_visits) ~ is_not_male + avg_pat_age + avg_pat_female_ratio + avg_pat_record_counts  | FUNC_TYPE,
#   data = subset_df, cluster = ~PRSN_ID
# )
# 
# 
# etable(dot_per_visits_minimal_model, dot_per_visits_basic_model, dot_per_visits_control_model)
# etable(dot_per_visits_minimal_model, dot_per_visits_basic_model, dot_per_visits_control_model, tex = T, file = "results/dot-residual-per-visits-model.tex")



dot_per_visits_minimal_model <- feols(
  c(total_dots_per_visits, total_dots_residuals_per_visits, total_func_dots_residuals_per_visits) ~ is_not_male,
  data = subset_df, cluster = ~PRSN_ID
)

dot_per_visits_basic_model <- feols(
  c(total_dots_per_visits, total_dots_residuals_per_visits, total_func_dots_residuals_per_visits) ~ is_not_male | FUNC_TYPE,
  data = subset_df, cluster = ~PRSN_ID
)


dot_per_visits_control_model <- feols(
  c(total_dots_per_visits, total_dots_residuals_per_visits, total_func_dots_residuals_per_visits) ~ is_not_male + avg_pat_age + avg_pat_female_ratio + avg_pat_record_counts  | FUNC_TYPE,
  data = subset_df, cluster = ~PRSN_ID
)
etable(dot_per_visits_minimal_model, dot_per_visits_basic_model, dot_per_visits_control_model)
etable(dot_per_visits_minimal_model, dot_per_visits_basic_model, dot_per_visits_control_model, tex = T, file = "results/residualized-dots-per-visits.tex")


# Testing -----------------------------------------------------------------


tmp <- open_dataset("data/processed/visit-level/year=2020/data-12.parquet") |>
  filter(total_dots_residuals != total_func_type_dots_residuals ) |>
  collect()




tmp <- open_dataset("data/processed/visit-level/year=2020/data-12.parquet") |>
  head() |>
  collect()








