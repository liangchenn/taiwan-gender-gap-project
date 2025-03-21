#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2025-02-11
#' - last_modified_at:
#'   - 
#'
#'
#' What does this file do?
#' =======================
#' - Check with each specialty (FUNC_TYPE)'s counts, visits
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


main_data <- open_dataset("data/processed/full-regression-data.parquet")

raw_df <- arrow::open_dataset(target_files) |>
  rename(raw_total_dots = total_dots) |>
  inner_join(main_data, by = c("year", "month", "HOSP_ID", "FUNC_TYPE", "PRSN_ID")) |>
  collect() |>
  setDT()




gender_summary_df <- raw_df[
  , .(
    total_cases = sum(n_cases, na.rm = T),
    unique_doctors = uniqueN(PRSN_ID)
  )
  , by = .(FUNC_TYPE, is_not_male)
][, `:=`(overall_cases = sum(total_cases), overall_doctors = sum(unique_doctors)), by = .(FUNC_TYPE)][
  order(FUNC_TYPE, is_not_male)
][, case_ratio := total_cases / overall_cases][, doctor_ratio := unique_doctors / overall_doctors]



target_gender_summary_df <- gender_summary_df[unique_doctors > 3]

fwrite(target_gender_summary_df, "results/specialty-summary-stats.csv")






