#' README
#' ======
#' 
#' This file combined all files in 2020 and do the estimation
#' 
#' #TODO: write the description



# Packages ----------------------------------------------------------------

library(data.table)
library(dplyr)
library(arrow)
library(fixest)

# Setups ------------------------------------------------------------------

# (1) working directory

WORKING_DIR_PATH <- fs::path("E:/H111235/liangcheng/gender-gap/")

if (fs::dir_exists(WORKING_DIR_PATH)) {
  setwd(WORKING_DIR_PATH)
  message(sprintf("Successfully set the cwd to %s", WORKING_DIR_PATH))
} else {
  message(sprintf("%s not exists, please check the directory path.", WORKING_DIR_PATH))
}


# Data --------------------------------------------------------------------

data_folder <- "data/processed/monthly-work-salary/"

data_files <- list.files(data_folder, pattern = "*.parquet", full.names = T)



data_list <- lapply(data_files, arrow::read_parquet)

raw_df <- rbindlist(data_list)

rm(data_list); gc()





# Aggregations ------------------------------------------------------------

sample_df <- raw_df %>% sample_n(20)

s = Sys.time()
annual_df <- raw_df[
  , .(
    n_visits = sum(n_visits),
    n_work_days = sum(n_work_days),
    annual_salary = sum(ID1_AMT),
    average_monthly_salary = mean(ID1_AMT),
    n_work_weeks = n_distinct(isoweek),
    n_work_months = n_distinct(month),
    total_dots = sum(total_dots),
    age = median(time_length(current_year-birth_year, unit = 'year'))
  ),
  by = .(year, HOSP_ID, PRSN_ID, ID_ROC, ID_S, FUNC_TYPE)
]
e = Sys.time()
print(e-s)


write_parquet(annual_df, "data/processed/temp-annual-data-2020.parquet")




# Estimation --------------------------------------------------------------

est_data <- copy(annual_df)[
  , `:=`(
    is_not_male = fifelse(ID_S == 1, 0, 1),
    is_not_taiwanese = fifelse(ID_ROC == 1, 0, 1),
    raw_salary = salary,
    salary = average_monthly_salary
  )
]


minimal_regression <- feols(
  salary ~ is_not_male,
  data = est_data
)


basic_regression_raw <- feols(
  salary ~ is_not_male + age + age**2 | HOSP_ID + FUNC_TYPE,
  data = est_data,
  cluster = ~HOSP_ID + FUNC_TYPE
)

time_regression_raw <- feols(
  salary ~ is_not_male + age + age**2 + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_work_months) | HOSP_ID + FUNC_TYPE,
  data = est_data,
  cluster = ~HOSP_ID + FUNC_TYPE
)

productivity_regression_raw <- feols(
  salary ~ is_not_male + age + age**2 + log(n_visits) + log(n_work_days) +  + log(n_work_weeks) + log(n_work_months) + log(total_dots) | HOSP_ID + FUNC_TYPE,
  data = est_data,
  cluster = ~HOSP_ID + FUNC_TYPE
)


basic_regression_log <- feols(
  log(salary) ~ is_not_male + age + age**2 | HOSP_ID + FUNC_TYPE,
  data = est_data,
  cluster = ~HOSP_ID + FUNC_TYPE
)

time_regression_log <- feols(
  log(salary) ~ is_not_male + age + age**2 + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_work_months) | HOSP_ID + FUNC_TYPE,
  data = est_data,
  cluster = ~HOSP_ID + FUNC_TYPE
)


productivity_regression_log <- feols(
  log(salary) ~ is_not_male + age + age**2 + log(n_visits) + log(n_work_days) + log(n_work_weeks) + log(n_work_months) + log(total_dots) | HOSP_ID + FUNC_TYPE,
  data = est_data,
  cluster = ~HOSP_ID + FUNC_TYPE
)


esttable(
  minimal_regression,
  basic_regression_raw, 
  time_regression_raw,
  productivity_regression_raw,
  basic_regression_log,
  time_regression_log,
  productivity_regression_log,
  markdown = T
)







