#' README
#' ======
#'
#' What does this file do?
#' =======================
#' This script creates the final data for regression estimation
#'
#' It use the estimation data (or estimation data w/ experience) as main.
#' Then append the following info:
#'  - wday working status
#'  - doctors' ICD diagnosis distribution (開了多少診斷\主責多少unique病症)
#'  - patients' ICD information in previous year (Handle 的病人在去年有多嚴重)
#'  - (2024-10-23) patients' age and gender in current year-month
#'
#'
#' What does this file take?
#' =========================
#' - see Data Section
#'
#'
#' What does this file output?
#' ===========================
#' - OPDTE intermediate data in data/raw/year={yyyy}/part-0.parquet
#'
#'


# Package -----------------------------------------------------------------

library(arrow)
library(data.table)
library(dplyr)


# Data --------------------------------------------------------------------


# (1) latest estimation data set

# raw_df <- arrow::open_dataset("data/processed/latest-estimation-data.parquet")
# raw_df <- arrow::open_dataset("data/processed/latest-estimation-data-with-exp-2016-2020.parquet")

raw_df <- arrow::open_dataset("data/processed/full-estimation-data-with-exp.parquet")



# (2-0)
# estimation_data <- arrow::open_dataset("data/processed/full-estimation-data.parquet")
# experience_data <- arrow::open_dataset("data/processed/cumulative-work-experience-data-2000-2020.parquet") |>
#   select(year, PRSN_ID, cum_total_dots, cum_total_visits, n_years)
#
#
# merged_data <- estimation_data |>
#   left_join(experience_data, by = c("year", "PRSN_ID")) |>
#   collect()
#
# arrow::write_parquet(merged_data, "data/processed/full-estimation-data-with-exp.parquet")



# (2-1) optional: wday working status
wday_work_data_files <- list.files("data/processed/work-wday-uniqueN//", pattern = '*.parquet', full.names = T) |> tail(5)
wday_work_data <- arrow::open_dataset(wday_work_data_files)


# (2-2) optional: ICD diagnosis data
# icd data
# icd_data_files <- list.files("E:/H111235/liangcheng/gender-gap/data/processed/icd-distribution/", pattern = "*.parquet", full.names = T) |> tail(5)
icd_data_files <- list.files("data/processed/icd-patients/", pattern = "*.parquet", full.names = T)


#TODO: You need to modify the start and end year
icd_df <- open_dataset(icd_data_files) %>%
  filter(year %in% 2000:2020) %>%
  group_by(year, month, PRSN_ID) %>%
  summarise(
    total_icds = sum(total_icds, na.rm = T),
    unique_icds = sum(unique_icds, na.rm = T)
  )


# (2-3) optional: patients' characteristics for a doctors
doctor_patients_file <- "data/processed/doctor-patients/full-data-2000-2020.parquet"

doctor_patients_data <- open_dataset(doctor_patients_file)


# (2-4) optional: hosp info
hosp_info_file <- "data/processed/hosp-info/full-hospital-info-2020-2000.parquet"
hosp_info_data <- open_dataset(hosp_info_file) |>
  distinct()


# (2-5) optional: patients' age, gender monthly average for a doctor
avg_patients_file <- "data/processed/doctor-pat-age/full-data-2000-2020.parquet"
avg_patients_data <- open_dataset(avg_patients_file)


# (3) compose and collect raw data

raw_df <- raw_df |>
  #FIXME: here we encounter year.x and year.y
  #NOTE: but the joining key have already use year, so might be raw_df merging issue
  #NOTE: here I use rename to create a new column called year to temporily solve this issue
  #FIXME: would need to go back to fix and debug raw_df merging process
  rename(year = year.x) |>
  left_join(wday_work_data, by = c("year", "month", "PRSN_ID")) |>
  left_join(icd_df, by = c("year", "month", "PRSN_ID")) |>
  left_join(doctor_patients_data, by = c("year", "month", "PRSN_ID")) |>
  left_join(hosp_info_data, by = c("HOSP_ID")) |>
  left_join(avg_patients_data, by = c("year", "month", "PRSN_ID"))


raw_df <- collect(raw_df)

raw_df[, gender := fifelse(ID_S == 1, "Male", "Female")]
raw_df[, age := as.integer(lubridate::time_length(current_year - birth_year, unit = 'year'))]
raw_df[, roc := fifelse(ID_ROC == 0, 1, 0)]




# (4) construct estimation data
est_data <- copy(raw_df)[
  , `:=`(
    is_not_male = fifelse(ID_S == 1, 0, 1),
    is_not_taiwanese = fifelse(ID_ROC == 0, 0, 1),
    age = as.integer(age),
    cohort_year = fifelse(month(birth_year) >= 9, year(birth_year) + 1, year(birth_year)),
    # FIXME: typo in is_employee column, should be is_employer
    is_employer = is_employee
  )
][age %in% 18:65][!is.na(ID_STATUS)][cohort_year >= 1976][is_employer == 0]
#note: cohort year >= 1976 will eliminate around 78% of observations

arrow::write_parquet(est_data, "data/processed/full-regression-data.parquet")
arrow::write_parquet(raw_df, "data/processed/raw-full-regression-data.parquet")




# [Optional] Merge with clustered results ---------------------------------

# cluster_label_df <- arrow::read_parquet("data/processed/latest-cluster-labels.parquet")
#
# est_data <- merge.data.table(est_data, cluster_label_df, by = c("year", "PRSN_ID"), all.x = T, all.y = F)
#
#
#
# est_data_valid <- merge.data.table(est_data, target_users, by = c("year", "PRSN_ID"), all.x = F, all.y = F)
#
# nrow(est_data_valid) / nrow(est_data)
