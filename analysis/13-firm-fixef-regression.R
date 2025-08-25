#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2025-04-09
#' - last_modified_at:
#'   - 2025-04-18:
#'      1. add hospital missing distribution by gender: M 11% F 28%
#'      2. add gap being explained stepwise by firm characteristics
#'   - 2025-05-19:
#'      1. add firm n_funcs, avg_age info
#'
#'
#' What does this file do?
#' =======================
#' - In analysis-09-new-decomp-analysis, we run regression to decompose the gender gap
#' - We further want to know that firm fixed effect was mainly driven by what factors?
#' 
#' - In this file, we first run the AKM decomp regression for total dots
#' - Then we extract the firm fixefs and run fixef ~ firm characteristics
#'
#'
#' What does this file take?
#' =========================
#' - full regression data `data/processed/full-regression-data.parquet`
#' - pat visit level aggregation data `data/processed/visit-level/....parquet`
#' - new decomposition monthly data: `data/processed/new-decomp/year={year}/`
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
library(magrittr)
library(igraph) # this is for finding largest-connected set for fixef regression

library(tidyr)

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

# (3) filter for estimation data
est_df <- raw_df[total_predicted_dots > 0][!is.na(n_years)] |> copy() # remove around 5% of observation


# AKM regression ----------------------------------------------------------

# new AKM (1)~(2): find largest connected
comp1 <- decompose(graph_from_data_frame(est_df[, distinct(.SD), .SDcols = c("PRSN_ID", "HOSP_ID")], directed = F))
largest_cluster1 <- comp1[[which.max(length(comp1))]] |> igraph::as_data_frame() |> setDT()

comp2 <- decompose(graph_from_data_frame(est_df[, distinct(.SD), .SDcols = c("PRSN_ID", "FUNC_TYPE")], directed = F))
largest_cluster2 <- comp1[[which.max(length(comp2))]] |> igraph::as_data_frame() |> setDT()


target_PRSN_ID_list <- largest_cluster1$from |> unique()
target_HOSP_ID_list <- largest_cluster1$to |> unique()
target_FUNC_TYPE_list <- largest_cluster2$to |> unique()


target_df <- est_df[HOSP_ID %in% target_HOSP_ID_list][PRSN_ID %in% target_PRSN_ID_list]#[FUNC_TYPE %in% target_FUNC_TYPE_list]


# AKM (3): estimate ID+FUNC_TYPE multi-way fixefs
tw_fixef_model <- feols(log(total_dots) ~ n_years + n_years**2 | PRSN_ID + FUNC_TYPE + HOSP_ID, data = target_df)
fes <- fixef(tw_fixef_model)

individual_fe_df <- data.table(PRSN_ID=names(fes$PRSN_ID), individual_fe=fes$PRSN_ID)
specialty_fe_df <- data.table(FUNC_TYPE=names(fes$FUNC_TYPE), specialty_fe=fes$FUNC_TYPE)
firm_fe_df <- data.table(HOSP_ID=names(fes$HOSP_ID), firm_fe=fes$HOSP_ID)[!duplicated(HOSP_ID)]

# check if there exists multi-fixef value
anyDuplicated(firm_fe_df$HOSP_ID)
mean(duplicated(firm_fe_df$HOSP_ID))

anyDuplicated(individual_fe_df$PRSN_ID)
anyDuplicated(specialty_fe_df$FUNC_TYPE)



# Frim Fixef Regressions --------------------------------------------------

# main data
firm_fixef_df <- merge.data.table(
  target_df, firm_fe_df, by = c("HOSP_ID"), all.x = T
)
nrow(target_df) == nrow(firm_fixef_df)


# firm (hospital) characteristics data

hosptial_raw_data <- read_parquet("data/processed/hosp-info/full-hospital-info-2020-2000.parquet")

hospital_characteristic_df <- hosptial_raw_data[
  , `:=`(
    bed_size = as.numeric(O_BED_ALL),
    med_staff_size = as.numeric(DOC_00) - as.numeric(DOC_01),
    doctors_size = as.numeric(DOC_01),
    overall_med_staff_size = as.numeric(DOC_00)
  )
][
  , .(
    n_years_in_sample = .N,
    bed_size = mean(bed_size, na.rm = T),
    med_staff_size  = mean(med_staff_size , na.rm = T),
    doctor_size  = mean(doctors_size , na.rm = T),
    overall_med_staff_size = mean(overall_med_staff_size, na.rm = T),
    is_private  = mean(is_private , na.rm = T)
  )
  , by = .(HOSP_ID, HOS, CITY)
][!is.na(is_private)][, is_clinic := fifelse(HOS %in% 28:41, 1, 0)]

# hospital_data <- arrow::open_dataset("data/processed/hosp-info/full-hospital-info-2020-2000.parquet")
# # hospital with clinic dummy
# clinic_data <- hospital_data |>
#   mutate(is_clinic = ifelse(HOS %in% 28:41, 1, 0)) |>
#   # select(HOSP_ID, is_clinic) |>
#   # distinct()
#   collect() |>
#   as.data.table()


# merge hospital info into individual data
# ~8% HOSP_ID in target_df are in firm fe df


# here we tried different specifications: {total_dots (base case), n_cases, log(total_dots), log(n_cases)}

# 2. add avg_age of doc and n_funcs
hos_info_patch_df <- arrow::read_parquet("data/processed/hospital-info-patch/hospital-avg-info.parquet") |>
  as.data.table()
hos_info_patch_df[, HOSP_ID := as.character(HOSP_ID)]

hospital_characteristic_df <- merge(hospital_characteristic_df, hos_info_patch_df, by = c("HOSP_ID"), all.x = T)


firm_data <- merge(
  firm_fe_df, hospital_characteristic_df, by = c("HOSP_ID"), all.x = T
)


b00 <- feols(firm_fe ~ doctor_size, data = firm_data)
b0 <- feols(firm_fe ~ doctor_size | CITY, data = firm_data)
b1 <- feols(firm_fe ~ doctor_size + med_staff_size + is_private | CITY, data = firm_data)
b2 <- feols(firm_fe ~ med_staff_size + doctor_size + is_private + is_clinic | CITY, data = firm_data)
b3 <- feols(firm_fe ~ bed_size + med_staff_size + doctor_size | CITY + HOS, data = firm_data)
b4 <- feols(firm_fe ~ bed_size + med_staff_size + doctor_size + n_funcs + avg_age | CITY + HOS, data = firm_data)

# etable(b00, b0, b1, b2, b3, tex = T, file = 'log-cases-stepwise-regs-1.tex')
etable(b00, b0, b1, b2, b3, b4)



# firm fixed effect geo distribution --------------------------------------

# geo_distribution_df <- firm_data[
#   , .(
#     avg_firm_fe = mean(firm_fe, na.rm = T),
#     counts = .N, # hospital counts
#     category = 'log-cases'
#   )
#   , by = .(CITY)
# ]
# 
# # filter out <= 3 cases
# geo_distribution_df[counts <= 3, counts := NA_integer_]
# 
# fwrite(geo_distribution_df, "results/district-cases-firm-fe-distribution.csv")
# 
# # use taiwan city-district mapping info
# city_level_mapping <- fread("data/external/taiwan-city-code.csv")[
#   , .(CITY = city, CITY_CODE = sprintf("%04d", city) |> substr(1, 2), city_name = substr(city_name, 1, 3))
# ] |> distinct()
# city_level_mapping <- city_level_mapping[, .SD[1], by=.(CITY, CITY_CODE)]
# 
# 
# merged_geo_df <- merge.data.table(
#   firm_data, city_level_mapping, by = c("CITY"), all.x = T
# )
# 
# city_level_agg_df <- merged_geo_df[
#   , .(
#     avg_firm_fe = mean(firm_fe, na.rm = T),
#     counts = .N, # counts of hospital
#     category = 'log-cases'
#   )
#   , by = .(city_name)
# ]
# 
# # filter out <=3 cases
# city_level_agg_df[counts <= 3, counts := NA_integer_]
# write.csv(city_level_agg_df, "results/city-cases-firm-fe-distribution.csv", fileEncoding = 'big5')
# 
# # Post-Analysis -----------------------------------------------------------
# 
# # 1. is firm missing status different across genders?
# firm_label_data <- firm_data[, is_missing := fifelse(is.na(HOS), 1, 0)][, distinct(.SD), .SDcols = c('HOSP_ID', 'is_missing')]
# anyDuplicated(firm_label_data)
# 
# 
# merged_firm_raw_df <- merge.data.table(raw_df, firm_label_data, by = c("HOSP_ID"), all.x = T)
# nrow(merged_firm_raw_df) == nrow(raw_df)
# merged_firm_raw_df[is.na(is_missing), is_missing := 1]
# 
# merged_firm_raw_df[, .(mean(is_missing)), by=.(gender)]
# uniqueN(merged_firm_raw_df[is_missing == 1][is_not_male == 1]$PRSN_ID) / uniqueN(merged_firm_raw_df[is_not_male == 1]$PRSN_ID)
# uniqueN(merged_firm_raw_df[is_missing == 1][is_not_male == 0]$PRSN_ID) / uniqueN(merged_firm_raw_df[is_not_male == 0]$PRSN_ID)
# 
# 
# m <- feols(is_missing ~ is_not_male, data = merged_firm_raw_df)
# mm <- feols(is_missing ~ is_not_male | age, data = merged_firm_raw_df)
# 
# etable(m, mm)
# 
# 
# 
# # 2. 該怎麼呈現 gap 逐步被 firm size characteristics 解釋的情形?
# 
# #FIXME: here we need to consider (HOSP_ID, HOS) instead of original (HOSP_ID, HOS, CITY), since CITY would change over time
# 
# # firm_characteristics_data <- firm_data[, distinct(.SD), .SDcols = c("HOSP_ID", "firm_fe", "bed_size", "med_staff_size", "doctor_size", "is_clinic")]
# firm_characteristics_data <- firm_data[
#   , .(
#     firm_fe = mean(firm_fe),
#     n_years_in_sample = sum(n_years_in_sample),
#     bed_size = mean(bed_size, na.rm = T),
#     med_staff_size = mean(med_staff_size, na.rm = T),
#     doctor_size  = mean(doctor_size, na.rm = T),
#     is_clinic  = mean(is_clinic, na.rm = T)
#   )
#   , by = .(HOSP_ID)
# ]
# 
# 
# 
# merged_target_df <- merge.data.table(target_df, firm_characteristics_data, by = c("HOSP_ID"))
# 
# filtered_df <- merged_target_df[!is.na(bed_size)]
# 
# nrow(filtered_df) / nrow(merged_target_df) # 0.94
# 
# filtered_df[
#   , `:=`(
#     bed_size_portion = coef(m2)['bed_size'] * bed_size,
#     med_staff_size_portion = coef(m2)['med_staff_size'] * med_staff_size,
#     doctor_size_portion = coef(m2)['doctor_size'] * doctor_size
#   )
# ]
# 
# agg_df <- filtered_df[
#   , .(
#     log_outcome_mean = mean(log(n_cases)),
#     firm_fe_mean = mean(firm_fe),
#     bed_size_mean = mean(bed_size),
#     med_staff_size_mean = mean(med_staff_size),
#     doctor_size_mean = mean(doctor_size)
#   )
#   , by = .(is_not_male)
# ]
# 
# res <- agg_df |> 
#   pivot_wider(names_from = is_not_male, values_from = colnames(agg_df)[-1]) |>
#   mutate(
#     firm_fe_diff = firm_fe_mean_1 - firm_fe_mean_0,
#     med_staff_size_diff = med_staff_size_mean_1 - med_staff_size_mean_0,
#     bed_size_diff = bed_size_mean_1 - bed_size_mean_0,
#     doctor_size_diff = doctor_size_mean_1 - doctor_size_mean_0,
#   ) |>
#   select(firm_fe_diff, med_staff_size_diff, bed_size_diff, doctor_size_diff)
# 
# 
# fwrite(agg_df, "results/agg-difference-of-firm-X-by-gender.csv")
# 
# 
# total_diff <- -0.21
# bed_size_portion <- (-23.8 * -0.0030361329) / total_diff
# med_staff_portion <- (-14.0 * 0.0020140435) / total_diff
# doctor_size_portion <- (3.24 * 0.0006343819) / total_diff
# 
# 
# print(c(bed_size_portion, med_staff_portion, doctor_size_portion))
# 
# # Testing & Deprecated -----------------------------------------------------------------
# 
# 
# # b00 <- feols(firm_fe ~ bed_size, data = firm_data)
# # b0 <- feols(firm_fe ~ bed_size | CITY, data = firm_data)
# # b1 <- feols(firm_fe ~ bed_size + med_staff_size + is_private | CITY, data = firm_data)
# # b2 <- feols(firm_fe ~ bed_size + med_staff_size + doctor_size + is_private | CITY, data = firm_data)
# # b3 <- feols(firm_fe ~ bed_size + med_staff_size + doctor_size + is_private | CITY + HOS, data = firm_data)
# # 
# # etable(b00, b0, b1, b2, b3, tex = T, file = 'log-cases-stepwise-regs.tex')
# # etable(b00, b0, b1, b2, b3)
# 
# # 
# # m0 <- feols(firm_fe ~ bed_size + med_staff_size + doctor_size + is_private + is_clinic, data = firm_data)
# # m1 <- feols(firm_fe ~ bed_size + med_staff_size + doctor_size + is_private + is_clinic | CITY, data = firm_data)
# # m2 <- feols(firm_fe ~ bed_size + med_staff_size + doctor_size + is_private + is_clinic | CITY + HOS, data = firm_data)
# # 
# # etable(m0, m1, m2)
# # # etable(m0, m1, m2, tex = T, file = 'results/log-dots-firm-fixef-regression-basic.tex')
# # # etable(m0, m1, m2, tex = F, file = 'results/log-dots-firm-fixef-regression-basic.txt')
# # 
# # 
# # m0 <- feols(firm_fe ~ bed_size + med_staff_size + doctor_size + is_private + is_clinic + n_years_in_sample, data = firm_data)
# # m1 <- feols(firm_fe ~ bed_size + med_staff_size + doctor_size + is_private + is_clinic + n_years_in_sample, data = firm_data)
# # m2 <- feols(firm_fe ~ bed_size + med_staff_size + doctor_size + is_private + is_clinic + n_years_in_sample| HOS, data = firm_data)
# # 
# # # 
# # # etable(m0, m1, m2, tex = T, file = 'results/log-dots-firm-fixef-regression-advanced.tex')
# # # etable(m0, m1, m2, tex = F, file = 'results/log-dots-firm-fixef-regression-advanced.txt')
# # 
# # 
# # etable(m0, m1, m2)
