#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2025-03-21
#' - last_modified_at:
#'   - 2025-03-31: only use the main hospital for a doctor in a year
#'
#'
#' What does this file do?
#' =======================
#' - This file uses hospital info to distinguish which HOSP_ID is clinic/hospital
#' - Further, see how the doctors in our panel choose their career path
#'   - Plot the age - clinic ratio trend by gender
#'
#'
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
library(ggplot2)




# Dataset -----------------------------------------------------------------

# DATA_FOLDER <- "data/processed/new-decomp/*/*.parquet"
# target_files <- Sys.glob(DATA_FOLDER)


# hospital data
hospital_data <- arrow::open_dataset("data/processed/hosp-info/full-hospital-info-2020-2000.parquet")



clinic_data <- hospital_data |>
  mutate(is_clinic = ifelse(HOS %in% 28:41, 1, 0)) |>
  select(HOSP_ID, is_clinic) |>
  distinct()


main_data <- open_dataset("data/processed/full-regression-data.parquet")



# Pre-processing ----------------------------------------------------------

# counter_df <- main_data |>
#   group_by(PRSN_ID, year, HOSP_ID) |>
#   summarise(
#     total_dots = sum(total_dots, na.rm = T),
#     n_visits = sum(n_visits, na.rm = T)
#   ) |>
#   collect() |>
#   as.data.table()
# 
# setorder(counter_df, year, PRSN_ID, -total_dots)
# 
# main_hospital_df <- counter_df[, .SD[1], by = .(year, PRSN_ID)][, .(year, PRSN_ID, HOSP_ID)]
# 
# arrow::write_parquet(main_hospital_df, "data/processed/annual-main-hospital.parquet")


main_hospital_data <- arrow::open_dataset("data/processed/annual-main-hospital.parquet")

df <- main_data |>
  # group_by(year, PRSN_ID, ID, HOSP_ID, )
  #NOTE: calc annaul main hospital for a doctor to avoid multi hos in one year case
  inner_join(main_hospital_data, by = c("year", "PRSN_ID", "HOSP_ID")) |>
  left_join(clinic_data, by = c("HOSP_ID")) |>
  collect() |>
  as.data.table()
  


agg_df <- df[
  , .(
    # clinic_ratio = mean(is_clinic, na.rm = T),
    total_uids = uniqueN(PRSN_ID),
    clinic_uids = uniqueN(PRSN_ID[is_clinic == 1])
    )
  , by = .(age, gender)
]



# agg_df[, uid_clinic_ratio := clinic_uids / total_uids]

# censorship
agg_df[, total_uids := fifelse(total_uids <= 3, NA_integer_, total_uids)]
agg_df[, clinic_uids := fifelse(clinic_uids <= 3, NA_integer_, clinic_uids)]



ggplot(agg_df)+
  aes(x=age, y=clinic_ratio, color=gender)+
  geom_line()


ggplot(agg_df[age >= 25])+
  aes(x=age, y=uid_clinic_ratio, color=gender)+
  geom_line()


fwrite(agg_df, "results/doctor-age-clinic-ratio.csv")


# Testing -----------------------------------------------------------------






