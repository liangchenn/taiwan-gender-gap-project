#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2025-01-23
#' - last_modified_at:
#'   - 2025-02-06: correct the AKM calculation
#'   - 2025-02-08: use correct new decomp data
#'   - 2025-02-11: modify AKM to accommodate all genders into regression, instead of reg separately
#'   - 2025-02-17: fix AKM estimation decomposition
#'   - 2025-02-19: check the fixef() abnormality (i.e., dup fix effects)
#'   - 2025-03-03: keep only large connected set
#'   - 2025-03-07: use lcs + one-time FE estimation (previously do HOSP-ID first)  --> we cancel this afterwards
#'   - 2025-03-20: make sure to use this fmla: Y ~ n_exp_y + n_exp_y^2 | HOSP + FUNC + ID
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
library(igraph)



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


# get_metric_delta <- function(outcome, target_df) {
#   
#   # create regression formula
#   fmla <- as.formula(sprintf("%s ~ n_years | PRSN_ID + HOSP_ID + FUNC_TYPE", outcome))
#   
#   # split to male and female data sets and estimate respectively
#   male_model <- feols(fmla, data = target_df[is_not_male == 0])
#   female_model <- feols(fmla, data = target_df[is_not_male == 1])
#   
#   # work variable coef diff
#   work_observable_diff <- coef(female_model) - coef(male_model)
#   
#   # fix effects coef diff
#   male_fes <- fixef(male_model)
#   female_fes <- fixef(female_model)
#   
#   individual_diff <- mean(female_fes$PRSN_ID) - mean(male_fes$PRSN_ID)
#   firm_diff <- mean(female_fes$HOSP_ID) - mean(male_fes$HOSP_ID)
#   specialty_diff <- mean(female_fes$FUNC_TYPE) - mean(male_fes$FUNC_TYPE)
#   
#   # result container
#   results <- list()
#   results$work_observable_difference <- work_observable_diff
#   results$individual_fe_difference <- individual_diff
#   results$firm_fe_difference <- firm_diff
#   results$specialty_fe_difference <- specialty_diff
#   
#   return(results)
# }


# tmp <- get_metric_delta("log(n_cases)", target_df = raw_df)
# 
# data.table(category=names(tmp), diff=tmp)

# analysis ----------------------------------------------------------------

# outcomes <- c(
#   "log(n_cases)", "log(avg_visit_quality)", "log(case_performance)",
#   "log(func_avg_visit_quality)", "log(func_case_performance)"
#   )
# 
# outcome_results <- list()
# for (outcome in outcomes) {
#   # metric difference between male and female: E[metric|female] - E[metric|female]
#   differences <- get_metric_delta(outcome = outcome, target_df = raw_df)
#   
#   # akm diff table
#   akm_table <- data.table(
#     category = names(differences),
#     diff = differences,
#     outcome = outcome
#   )
#   
#   outcome_results <- append(outcome_results, list(akm_table))
# }
# 
# result_df <- rbindlist(outcome_results)
# 
# table(raw_df$is_not_male) / nrow(raw_df)
# 
# 
# fwrite(result_df, "results/AKM-decomposition-result-full.csv")


est_df <- raw_df[total_predicted_dots > 0][!is.na(n_years)] |> copy() # remove around 5% of observation



# # AKM (1): remove HOSP_ID fixed effect
# 
# hosp_demean_model <- feols(log(total_predicted_dots) ~ 1 | HOSP_ID, data = est_df)
# firm_fe <- fixef(hosp_demean_model)$HOSP_ID
# firm_fe_df <- data.table(HOSP_ID=names(firm_fe), firm_fe=firm_fe)[!duplicated(HOSP_ID)]
# est_df[, residual_metrics := hosp_demean_model$fitted.values]
# 
# 
# # AKM (2): find largest connected set for ID + FUNC_TYPE
# comp <- decompose(graph_from_data_frame(est_df[, distinct(.SD), .SDcols = c("PRSN_ID", "FUNC_TYPE")], directed = F))
# largest_cluster <- comp[[which.max(length(comp))]] |> igraph::as_data_frame() |> setDT()
# 
# akm_est_df <- est_df[PRSN_ID %in% largest_cluster$from][FUNC_TYPE %in% largest_cluster$to]


# new AKM (1)~(2): find largest connected
comp1 <- decompose(graph_from_data_frame(est_df[, distinct(.SD), .SDcols = c("PRSN_ID", "HOSP_ID")], directed = F))
largest_cluster1 <- comp1[[which.max(length(comp1))]] |> igraph::as_data_frame() |> setDT()

comp2 <- decompose(graph_from_data_frame(est_df[, distinct(.SD), .SDcols = c("PRSN_ID", "FUNC_TYPE")], directed = F))
largest_cluster2 <- comp1[[which.max(length(comp2))]] |> igraph::as_data_frame() |> setDT()


target_PRSN_ID_list <- largest_cluster1$from |> unique()
target_HOSP_ID_list <- largest_cluster1$to |> unique()
target_FUNC_TYPE_list <- largest_cluster2$to |> unique()


akm_est_df <- est_df[HOSP_ID %in% target_HOSP_ID_list][PRSN_ID %in% target_PRSN_ID_list]#[FUNC_TYPE %in% target_FUNC_TYPE_list]


# AKM (3): estimate ID+FUNC_TYPE multi-way fixefs
tw_fixef_model <- feols(total_dots ~ n_years | PRSN_ID + FUNC_TYPE + HOSP_ID, data = akm_est_df)
fes <- fixef(tw_fixef_model)

individual_fe_df <- data.table(PRSN_ID=names(fes$PRSN_ID), individual_fe=fes$PRSN_ID)
specialty_fe_df <- data.table(FUNC_TYPE=names(fes$FUNC_TYPE), specialty_fe=fes$FUNC_TYPE)
firm_fe_df <- data.table(HOSP_ID=names(fes$HOSP_ID), firm_fe=fes$HOSP_ID)[!duplicated(HOSP_ID)]


anyDuplicated(firm_fe_df$HOSP_ID)
mean(duplicated(firm_fe_df$HOSP_ID))

anyDuplicated(individual_fe_df$PRSN_ID)
anyDuplicated(specialty_fe_df$FUNC_TYPE)


# AKM (4): merge back to original estimation data and calculate avg. gender difference

merged_akm_df <- akm_est_df |> 
  merge(firm_fe_df, by = c("HOSP_ID"), all.x = T) |>
  merge(individual_fe_df, by = c("PRSN_ID"), all.x = T) |>
  merge(specialty_fe_df, by = c("FUNC_TYPE"), all.x = T)


merged_akm_df[, work_observables := n_years * coef(tw_fixef_model)]



agg_gender_df <- merged_akm_df[!is.na(firm_fe)][
  , .(
    avg_individual_effect = mean(individual_fe),
    avg_specialty_effect = mean(specialty_fe),
    avg_firm_effect = mean(firm_fe),
    avg_work_observables = mean(work_observables)
  )
  , by = .(is_not_male)
]

agg_gender_df

# AKM functions -----------------------------------------------------------

get_gender_difference <- function(outcome, akm_est_df) {
  
  # AKM (0): outcome formula
  fmla <- as.formula(sprintf("%s ~ n_years + n_years^2 | PRSN_ID + FUNC_TYPE + HOSP_ID", outcome))
  
  
  # AKM (3): estimate ID+FUNC_TYPE two-way fixefs
  tw_fixef_model <- feols(fmla, data = akm_est_df)
  fes <- fixef(tw_fixef_model)
  
  
  individual_fe_df <- data.table(PRSN_ID=names(fes$PRSN_ID), individual_fe=fes$PRSN_ID)
  specialty_fe_df <- data.table(FUNC_TYPE=names(fes$FUNC_TYPE), specialty_fe=fes$FUNC_TYPE)
  firm_fe_df <- data.table(HOSP_ID=names(fes$HOSP_ID), firm_fe=fes$HOSP_ID)[!duplicated(HOSP_ID)]
  
  
  # AKM (4): merge back to original estimation data and calculate avg. gender difference
  
  merged_akm_df <- akm_est_df |> 
    merge(firm_fe_df, by = c("HOSP_ID"), all.x = T) |>
    merge(individual_fe_df, by = c("PRSN_ID"), all.x = T) |>
    merge(specialty_fe_df, by = c("FUNC_TYPE"), all.x = T)
  
  merged_akm_df[, work_observables := n_years * coef(tw_fixef_model)]
  
  
  # AKM (4): calculate mean difference by genders
  agg_gender_df <- merged_akm_df[!is.na(firm_fe)][
    , .(
      avg_individual_effect = mean(individual_fe),
      avg_specialty_effect = mean(specialty_fe),
      avg_firm_effect = mean(firm_fe),
      avg_work_observables = mean(work_observables)
    )
    , by = .(is_not_male)
  ][, outcome := outcome]
  
  
  
  return(agg_gender_df)
}


tmp <- get_gender_difference("log(total_dots)", est_df)



result_list <- c()
outcomes <- c(
  "log(total_dots)",
  "log(n_cases)",
  "log(avg_visit_quality)",
  "log(case_performance)"
)


for (i in seq_along(outcomes)) {
  outcome <- outcomes[i]
  sprintf("processing for %02d: %s", i, outcome) |> message()
  
  agg_df <- get_gender_difference(outcome, akm_est_df)
  
  result_list[[i]] <- agg_df
}


result_df <- rbindlist(result_list)

fwrite(result_df, "results/akm-decomposition-average-results-full-fixefs-latest-250321.csv")


tmp1 <- fread("results/akm-decomposition-average-results-full-fixefs-latest.csv")


# Gender Difference Calculation -------------------------------------------

metric_cols <- c("avg_work_observables", "avg_individual_effect", "avg_specialty_effect", "avg_firm_effect")
metric_col <- metric_cols[4]

dt <- tidyr::pivot_wider(
  result_df[, .SD, .SDcols = c("outcome", "is_not_male", metric_col)], id_cols = c("outcome"), 
  names_from = "is_not_male", 
  values_from = metric_col
) |> setDT()

dt[, diff := `1` - `0`]
dt[, type := metric_col]
dt




library(tidyr)


wide_data_original <- pivot_wider(
  tmp1, 
  id_cols = c('outcome'), 
  names_from = c('is_not_male'), 
  values_from = c('avg_individual_effect', 'avg_specialty_effect', 'avg_firm_effect', 'avg_work_observables')
) |>
  mutate(
    individual_diff = avg_individual_effect_1 - avg_individual_effect_0,
    specialty_diff = avg_specialty_effect_1 - avg_specialty_effect_0,
    firm_diff = avg_firm_effect_1 - avg_firm_effect_0,
    work_diff = avg_work_observables_1 - avg_work_observables_0
) |>
  select(outcome, individual_diff, specialty_diff, firm_diff, work_diff)


wide_data_after <- pivot_wider(
  result_df, 
  id_cols = c('outcome'), 
  names_from = c('is_not_male'), 
  values_from = c('avg_individual_effect', 'avg_specialty_effect', 'avg_firm_effect', 'avg_work_observables')
) |>
  mutate(
    individual_diff = avg_individual_effect_1 - avg_individual_effect_0,
    specialty_diff = avg_specialty_effect_1 - avg_specialty_effect_0,
    firm_diff = avg_firm_effect_1 - avg_firm_effect_0,
    work_diff = avg_work_observables_1 - avg_work_observables_0
  ) |>
  select(outcome, individual_diff, specialty_diff, firm_diff, work_diff)


wide_data_original
wide_data_after





