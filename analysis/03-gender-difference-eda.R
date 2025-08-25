#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-08-22
#' - last_modified_at: 
#'
#'
#' What does this file do?
#' =======================
#' - Explore difference in patients characteristics between male/female doctors
#'
#'
#' What does this file take?
#' =========================
#' - doctor-patients data in `data/processed/doctor-patients/year=yyyy/data-month.parquet`
#'  - this data set collects doctors' monthly patients records, and collect those patients' metrics in previous year
#'
#'
#' What does this file output?
#' ======================================
#' - 



# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)
library(ggplot2)
library(fixest)




# Functions ---------------------------------------------------------------

find_files_by_year <- function(year) {
  
  DATA_FOLDER <- "data/processed/doctor-patients/year=%d/" |> sprintf(year)
  
  target_files <- list.files(DATA_FOLDER, pattern = "*.parquet", full.names = T)
  
  return(target_files)
}


find_all_files <- function(start_year, end_year) {
  
  all_files <- c()
  for (y in start_year:end_year) {
    res <- find_files_by_year(y)
    all_files <- c(all_files, res)
  }
  
  return(all_files)
}





# Main --------------------------------------------------------------------


doctor_patients_data <- open_dataset(find_all_files(2020, 2016))


raw_df <- open_dataset("data/processed/latest-estimation-data-with-exp-2016-2020.parquet") |>
  left_join(doctor_patients_data, by = c("year", "month", "PRSN_ID")) |>
  collect()










# Testing -----------------------------------------------------------------


est_data <- copy(raw_df)[
  , `:=`(
    is_not_male = fifelse(ID_S == 1, 0, 1),
    is_not_taiwanese = fifelse(ID_ROC == 0, 0, 1),
    age = as.integer(age),
    cohort_year = fifelse(month(birth_year) >= 9, year(birth_year) + 1, year(birth_year))
  )
][age %in% 18:65][!is.na(ID_STATUS)][cohort_year >= 1976] # it is b/c the experience variable begins since 2000



outcome_variables <- c(
  "salary", "total_dots", "total_partial_dots",
  "n_work_days", "n_weekend_work_days", "is_wage_caped", "unique_patients",
  "avg_patients_past_total_dots", "avg_patients_past_total_visits",
  "avg_patients_past_unique_doctors", "avg_patients_past_unique_icds"
)


regression_model_formulas <- paste0(outcome_variables, " ~ is_not_male | age + FUNC_TYPE + HOSP_ID")




model_list <- list()
for (i in 1:length(regression_model_formulas)) {
  
  print(sprintf("estimating outcome = %s", outcome_variables[i]))
  
  tmp_model <- fixest::feols(as.formula(regression_model_formulas[i]), data = est_data, cluster = ~FUNC_TYPE)
  
  model_list[[i]] <- tmp_model
}


etable(model_list)




tmp <- collect(doctor_patients_data)
arrow::write_parquet(tmp, "data/processed/doctor-patients/all-data-2014-2020.parquet")
