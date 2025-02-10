#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2025-01-23
#' - last_modified_at:
#'   - 2025-02-06: correct the AKM calculation
#'   - 2025-02-08: use correct new decomp data
#'
#'
#' What does this file do?
#' =======================
#' - Perform new decomposition analysis w/ AKM model
#' - Use residualized dots to generate metrics:
#'   - average visit quality
#'   - case performance
#'
#' What does this file take?
#' =========================
#' - new decomposition monthly data: `data/processed/new-decomp/year={year}/`
#' 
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
library(magrittr)




# Dataset -----------------------------------------------------------------

DATA_FOLDER <- "data/processed/new-decomp/*/*.parquet"
target_files <- Sys.glob(DATA_FOLDER)




# Main --------------------------------------------------------------------

# 0. load data and merged with main data
# 3. merged with main estimation data

main_data <- open_dataset("data/processed/full-regression-data.parquet")

raw_df <- arrow::open_dataset(target_files) |>
  rename(raw_total_dots = total_dots) |>
  inner_join(main_data, by = c("year", "month", "HOSP_ID", "FUNC_TYPE", "PRSN_ID")) |>
  collect() |>
  setDT()


# 1. calculate metrics

# (1) visit quality = predicted dots / n_cases (N)

# log visit quality = ln(predicted dots) - ln(N)
raw_df[, avg_visit_quality := total_predicted_dots / n_cases]
raw_df[, func_avg_visit_quality := total_func_predicted_dots / n_cases]


# (2) performance = actual dots / predicted dots
raw_df[, case_performance := total_dots / total_predicted_dots]
raw_df[, func_case_performance := total_dots / total_func_predicted_dots]




# density(raw_df$case_performance) |> plot()
# density(raw_df$avg_visit_quality) |> plot()


# 3. AKM model estimation

# E[x|male] - E[x|female]

# 3-1. n_cases

# case_male_model <- feols(
#   log(n_cases) ~ n_years | PRSN_ID + HOSP_ID + FUNC_TYPE,
#   data = target_df[is_not_male == 0]
# )
# case_female_model <- feols(
#   log(n_cases) ~ n_years | PRSN_ID + HOSP_ID + FUNC_TYPE,
#   data = target_df[is_not_male == 1]
# )


get_metric_delta <- function(outcome, target_df) {
  
  # create regression formula
  fmla <- as.formula(sprintf("%s ~ n_years | PRSN_ID + HOSP_ID + FUNC_TYPE", outcome))
  
  # split to male and female data sets and estimate respectively
  male_model <- feols(fmla, data = target_df[is_not_male == 0])
  female_model <- feols(fmla, data = target_df[is_not_male == 1])
  
  # work variable coef diff
  work_observable_diff <- coef(female_model) - coef(male_model)
  
  # fix effects coef diff
  male_fes <- fixef(male_model)
  female_fes <- fixef(female_model)
  
  individual_diff <- mean(female_fes$PRSN_ID) - mean(male_fes$PRSN_ID)
  firm_diff <- mean(female_fes$HOSP_ID) - mean(male_fes$HOSP_ID)
  specialty_diff <- mean(female_fes$FUNC_TYPE) - mean(male_fes$FUNC_TYPE)
  
  # result container
  results <- list()
  results$work_observable_difference <- work_observable_diff
  results$individual_fe_difference <- individual_diff
  results$firm_fe_difference <- firm_diff
  results$specialty_fe_difference <- specialty_diff
  
  return(results)
}


# tmp <- get_metric_delta("log(n_cases)", target_df = raw_df)
# 
# data.table(category=names(tmp), diff=tmp)

# analysis ----------------------------------------------------------------

outcomes <- c(
  "log(n_cases)", "log(avg_visit_quality)", "log(case_performance)",
  "log(func_avg_visit_quality)", "log(func_case_performance)"
  )

outcome_results <- list()
for (outcome in outcomes) {
  # metric difference between male and female: E[metric|female] - E[metric|female]
  differences <- get_metric_delta(outcome = outcome, target_df = raw_df)
  
  # akm diff table
  akm_table <- data.table(
    category = names(differences),
    diff = differences,
    outcome = outcome
  )
  
  outcome_results <- append(outcome_results, list(akm_table))
}

result_df <- rbindlist(outcome_results)

table(raw_df$is_not_male) / nrow(raw_df)


fwrite(result_df, "results/AKM-decomposition-result-full.csv")


