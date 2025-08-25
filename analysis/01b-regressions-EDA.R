#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-08-26
#' - last_modified_at:
#'
#'
#' What does this file do?
#' =======================
#' - Do all regressions testings, explorations
#'
#' What does this file take?
#' =========================
#' - 1. estimation data stored at `data/processed/latest-estimation-data-with-exp-2016-2020.parquet`
#' - 2. ICD for doctors' diagnoses at `data/processed/icd-patients/`
#' - 3. work days data for doctors at `data/processed/work-wday/`
#' - 4. patients characteristics at `data/processed/doctor-patients`
#' - 5. hosp info at `data/processed/hosp-info/hospital-info-2020.parquet`
#'
#'
#' What does this file output?
#' ======================================
#' - 
#' 



# Packages ----------------------------------------------------------------

library(data.table)
library(dplyr)
library(arrow)
library(stringr)
library(fixest)


# Setups ------------------------------------------------------------------

# (1) working directory

WORKING_DIR_PATH <- fs::path("E:/H111235/liangcheng/gender-gap-new/")

if (fs::dir_exists(WORKING_DIR_PATH)) {
  setwd(WORKING_DIR_PATH)
  message(sprintf("Successfully set the cwd to %s", WORKING_DIR_PATH))
} else {
  message(sprintf("%s not exists, please check the directory path.", WORKING_DIR_PATH))
}


# Data --------------------------------------------------------------------


# (1) latest estimation data set

# raw_df <- arrow::read_parquet("data/processed/latest-estimation-data.parquet")
raw_df <- arrow::open_dataset("data/processed/latest-estimation-data-with-exp-2016-2020.parquet")


# (2-1) optional: wday working status
wday_work_data_files <- list.files("data/processed/work-wday-uniqueN//", pattern = '*.parquet', full.names = T) |> tail(5)
wday_work_data <- arrow::open_dataset(wday_work_data_files)


# (2-2) optional: ICD diagnosis data
# icd data
# icd_data_files <- list.files("E:/H111235/liangcheng/gender-gap/data/processed/icd-distribution/", pattern = "*.parquet", full.names = T) |> tail(5)
icd_data_files <- list.files("data/processed/icd-patients/", pattern = "*.parquet", full.names = T)


icd_df <- open_dataset(icd_data_files) %>%
  filter(year %in% 2016:2020) %>%
  group_by(year, month, PRSN_ID) %>%
  summarise(
    total_icds = sum(total_icds, na.rm = T),
    unique_icds = sum(unique_icds, na.rm = T)
  )


# (2-3) optional: patients' characteristics for a doctors
doctor_patients_file <- "data/processed/doctor-patients/all-data-2014-2020.parquet"

doctor_patients_data <- open_dataset(doctor_patients_file)


# (2-4) optional: hosp info
hosp_info_file <- "data/processed/hosp-info/hospital-info-2020.parquet"
hosp_info_data <- open_dataset(hosp_info_file) |>
  distinct()



# (3) compose and collect raw data

raw_df <- raw_df |>
  left_join(wday_work_data, by = c("year", "month", "PRSN_ID")) |>
  left_join(icd_df, by = c("year", "month", "PRSN_ID")) |>
  left_join(doctor_patients_data, by = c("year", "month", "PRSN_ID")) |>
  left_join(hosp_info_data, by = c("HOSP_ID"))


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
    cohort_year = fifelse(month(birth_year) >= 9, year(birth_year) + 1, year(birth_year))
  )
][age %in% 18:65][!is.na(ID_STATUS)][cohort_year >= 1976]


# fast restore
# arrow::write_parquet(est_data, "data/processed/regression-data-hosp-info.parquet")




# Estimations -------------------------------------------------------------

get_cluster_setting <- function(fe) {
  
  if (fe == " | age + HOSP_ID") {return("~HOSP_ID")}
  else if (fe == " | age + FUNC_TYPE") {return("~FUNC_TYPE")}
  else if (fe == " | age + FUNC_TYPE + HOSP_ID") {return("~HOSP_ID+FUNC_TYPE")}
  else {return(NULL)}
  
}


outcomes <- c(
  "salary",
  "total_dots"
)

FE_CONTROLS <- c(
  "", " | age", 
  " | age + HOSP_ID", " | age + FUNC_TYPE",
  " | age + FUNC_TYPE + HOSP_ID"
)


regression_model_fmlas1 <- c(
  # basic
  " ~ is_not_male",
  
  # working status and experience
  " ~ is_not_male + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_weekend_work_days+1) + log(cum_total_visits) + log(unique_icds) + n_years + total_dots + total_dots**2",
  
  # + wdays
  " ~ is_not_male + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_weekend_work_days+1) +
    log(cum_total_visits) + n_years + total_dots + total_dots**2 + 
    wday_2 + wday_3 + wday_4 + wday_5 + wday_6 + wday_7",
  
  # + patients characteristics
  " ~ is_not_male + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_weekend_work_days+1) +
    log(cum_total_visits) + n_years + log(unique_patients) + log(avg_patients_past_total_dots) + log(avg_patients_past_total_visits) +
    log(avg_patients_past_unique_doctors) + log(avg_patients_past_unique_icds) +
    total_dots + total_dots**2 +
    wday_2 + wday_3 + wday_4 + wday_5 + wday_6 + wday_7"
)

regression_model_fmlas2 <- c(
  # basic
  " ~ is_not_male",
  
  # working status and experience
  " ~ is_not_male + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_weekend_work_days+1) + log(cum_total_visits) + log(unique_icds) + n_years",
  
  # + wdays
  " ~ is_not_male + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_weekend_work_days+1) +
    log(cum_total_visits) + n_years +
    wday_2 + wday_3 + wday_4 + wday_5 + wday_6 + wday_7",
  
  # + patients characteristics
  " ~ is_not_male + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_weekend_work_days+1) +
    log(cum_total_visits) + n_years + log(unique_patients) + log(avg_patients_past_total_dots) + log(avg_patients_past_total_visits) +
    log(avg_patients_past_unique_doctors) + log(avg_patients_past_unique_icds) +
    wday_2 + wday_3 + wday_4 + wday_5 + wday_6 + wday_7"
)


fmlas_table1 <- expand.grid(outcomes[1], regression_model_fmlas1, FE_CONTROLS) |> setDT()
fmlas_table2 <- expand.grid(outcomes[2], regression_model_fmlas2, FE_CONTROLS) |> setDT()

fmlas_table <- rbind(fmlas_table1, fmlas_table2)

fmlas_table[
  , `:=`(outcome = Var1, body = Var2, fe = Var3)
]

fmlas_table[, fmla := paste0(outcome, body, fe)]
fmlas_table[, cluster := lapply(fe, get_cluster_setting)]
fmlas_table$fmla[40]
fmlas_table$cluster[40]


model_list <- list()

for (i in 1:nrow(fmlas_table)) {
  
  fmla <- fmlas_table$fmla[i]
  cluster <- fmlas_table$cluster[[i]]
  
  
  print(sprintf("...estimating %d-th fmla", i))
  print("")
  
  tmpmodel <- feols(as.formula(fmla), data = est_data, cluster = NULL)
  
  model_list[[i]] <- tmpmodel
  
}




saveRDS(model_list, "data/models.rds")



tmp <- model_list[[10]]


res <- tmp$coeftable
setDT(res)

res[, se := tmp$se]
res[, ]
res[, var := tmp$coeftable |> names()]
res[, nobs := tmp$nobs]


tmp$coeftable |> names()
tmp$fixef_vars
tmp$fitted.values



tmp$fml


tidy_model <- function(model, index) {
  
  res <- model$coeftable |> as.data.table()
  
  
  res[, se := model$se]
  res[, nobs := model$nobs]
  # res[, fmla := model$fml |> as.character()]
  res[, vars := names(model$coefficients)]
  res[, index := index]
  
  return(res)
}


table_list <- list()

for (i in 1:length(model_list)) {
  
  
  tmptable <- tidy_model(model_list[[i]], index = i)
  
  table_list[[i]] <- tmptable
  
}

table_df <- rbindlist(table_list)
fwrite(table_df, "results/regressions/all-regressions.csv")






# EDA ---------------------------------------------------------------------


library(ggplot2)

# Why HOSP_ID and FUNC_TYPE will absorb similar variations?


m <- model_list[[20]]


etable(m)

fes <- fixef(m)

scatter.smooth(fes$FUNC_TYPE, fes$HOSP_ID)




est_data

hosp_df <- est_data[
  , .(
    unique_doctors = uniqueN(PRSN_ID),
    unique_func_types = uniqueN(FUNC_TYPE)
  )
  , by = .(HOSP_ID)
]
hist(hosp_df$unique_func_types)
summary(hosp_df$unique_func_types)
summary(hosp_df$unique_doctors)


hosp_df[unique_doctors >= 10]$unique_func_type |> summary()


raw_est_data <- copy(est_data)


target_hosp_ids <- hosp_df[unique_func_types >= 3]$HOSP_ID

est_data <- est_data[HOSP_ID %in% target_hosp_ids]


target_fmla_df <- fmlas_table[body == " ~ is_not_male"]

model_list <- list()

for (i in 1:nrow(target_fmla_df)) {
  
  fmla <- target_fmla_df$fmla[i]
  cluster <- target_fmla_df$cluster[[i]]
  
  
  print(sprintf("...estimating %d-th fmla", i))
  print("")
  
  tmpmodel <- feols(as.formula(fmla), data = est_data, cluster = NULL)
  
  model_list[[i]] <- tmpmodel
  
}

etable(model_list)




# EDA on HOSP cities ------------------------------------------------------


m00 <- feols(
  salary ~ is_not_male + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_weekend_work_days+1) +
    log(cum_total_visits) + n_years + log(unique_patients) + log(avg_patients_past_total_dots) + log(avg_patients_past_total_visits) +
    log(avg_patients_past_unique_doctors) + log(avg_patients_past_unique_icds) +   total_dots + total_dots**2 +
    wday_2 + wday_3 + wday_4 + wday_5 + wday_6 + wday_7 | age,
  data = est_data
)

m0 <- feols(
  salary ~ is_not_male + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_weekend_work_days+1) +
    log(cum_total_visits) + n_years + log(unique_patients) + log(avg_patients_past_total_dots) + log(avg_patients_past_total_visits) +
    log(avg_patients_past_unique_doctors) + log(avg_patients_past_unique_icds) +    total_dots + total_dots**2 +
    wday_2 + wday_3 + wday_4 + wday_5 + wday_6 + wday_7 | age + CITY,
  data = est_data, cluster = ~CITY
)

m10 <- feols(
  salary ~ is_not_male + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_weekend_work_days+1) +
    log(cum_total_visits) + n_years + log(unique_patients) + log(avg_patients_past_total_dots) + log(avg_patients_past_total_visits) +
    log(avg_patients_past_unique_doctors) + log(avg_patients_past_unique_icds) +    total_dots + total_dots**2 +
    wday_2 + wday_3 + wday_4 + wday_5 + wday_6 + wday_7 | age + CITY + FUNC_TYPE,
  data = est_data, cluster = ~CITY+FUNC_TYPE
)


m11 <- feols(
  salary ~ is_not_male + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_weekend_work_days+1) +
    log(cum_total_visits) + n_years + log(unique_patients) + log(avg_patients_past_total_dots) + log(avg_patients_past_total_visits) +
    log(avg_patients_past_unique_doctors) + log(avg_patients_past_unique_icds) +    total_dots + total_dots**2 +
    wday_2 + wday_3 + wday_4 + wday_5 + wday_6 + wday_7 | age + CITY + HOSP_ID,
  data = est_data, cluster = ~CITY+HOSP_ID
)

m2 <- feols(
  salary ~ is_not_male + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_weekend_work_days+1) +
    log(cum_total_visits) + n_years + log(unique_patients) + log(avg_patients_past_total_dots) + log(avg_patients_past_total_visits) +
    log(avg_patients_past_unique_doctors) + log(avg_patients_past_unique_icds) +    total_dots + total_dots**2 +
    wday_2 + wday_3 + wday_4 + wday_5 + wday_6 + wday_7 | age + CITY + HOSP_ID + FUNC_TYPE,
  data = est_data, cluster = ~HOSP_ID+FUNC_TYPE
)

m3 <- feols(
  salary ~ is_not_male + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_weekend_work_days+1) +
    log(cum_total_visits) + n_years + log(unique_patients) + log(avg_patients_past_total_dots) + log(avg_patients_past_total_visits) +
    log(avg_patients_past_unique_doctors) + log(avg_patients_past_unique_icds) +    total_dots + total_dots**2 +
    wday_2 + wday_3 + wday_4 + wday_5 + wday_6 + wday_7 + is_private + log(DOC_00)
    | age + CITY + HOSP_ID + FUNC_TYPE,
  data = est_data, cluster = ~HOSP_ID+FUNC_TYPE
)

etable(m00, m0, m10, m11, m2, m3)



raw_models <- list()
all_models <- list()
for (y in 2016:2020) {
  
  i <- y - 2015
  
  raw_m <- feols(salary ~ is_not_male, data = est_data[year == y])
  
  all_m <- feols(
    salary ~ is_not_male + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_weekend_work_days+1) +
      log(cum_total_visits) + n_years + log(unique_patients) + log(avg_patients_past_total_dots) + log(avg_patients_past_total_visits) +
      log(avg_patients_past_unique_doctors) + log(avg_patients_past_unique_icds) +    total_dots + total_dots**2 +
      wday_2 + wday_3 + wday_4 + wday_5 + wday_6 + wday_7 + is_private + log(DOC_00)
    | age + CITY + HOSP_ID + FUNC_TYPE,
    data = est_data[year==y], cluster = ~HOSP_ID+FUNC_TYPE
  )
  
  raw_models[[i]] <- raw_m
  all_models[[i]] <- all_m
}




all_models[[3]]$collin.var

etable(all_models)
etable(raw_models)







