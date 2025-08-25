#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-08-30
#' - last_modified_at: 
#'
#'
#' What does this file do?
#' =======================
#' - Explore gender gap between func types
#'
#'
#' What does this file take?
#' =========================
#' - Estimation data `data/processed/regression-data.parquet`
#'
#' What does this file output?
#' ======================================
#' - 



# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)
library(fixest)



# Setups ------------------------------------------------------------------

DATA_FILE <- "data/processed/regression-data.parquet"



# Main --------------------------------------------------------------------

raw_df <- arrow::read_parquet(DATA_FILE)


df <- as.data.table(raw_df)

df[, visits_per_day := n_visits / n_work_days]
df[, total_dots_per_visits := total_dots / n_visits]
df[, salary_per_dots := salary / total_dots]


tmp <- head(df)


# Group Difference

# 1. by year
group_df <- df[
  , .(
    N = uniqueN(PRSN_ID),
    salary = mean(salary, na.rm = T),
    total_dots = mean(total_dots, na.rm = T),
    age = mean(age, na.rm = T),
    n_visits = mean(n_visits, na.rm = T)
  )
  , by = .(year, FUNC_TYPE, is_not_male)
][, N := fifelse(N <= 3, "<=3", as.character(N))][
  , n_visits := fifelse(n_visits <= 3, "<=3", as.character(round(n_visits, 3)))
]

fwrite(group_df, "results/annual-func-type-diff-2016-2020.csv")

# 2. Overall
group_df <- df[
  , .(
    N = uniqueN(PRSN_ID),
    salary = mean(salary, na.rm = T),
    total_dots = mean(total_dots, na.rm = T),
    age = mean(age, na.rm = T),
    n_visits = mean(n_visits, na.rm = T)
  )
  , by = .(FUNC_TYPE, is_not_male)
][, N := fifelse(N <= 3, "<=3", as.character(N))][
  , n_visits := fifelse(n_visits <= 3, "<=3", as.character(round(n_visits, 3)))
]

fwrite(group_df, "results/func-type-diff-2016-2020.csv")




diff_df <- df[ID_S %in% 1:2][
  , .(
    mean_salary = mean(salary, na.rm = T)
  )
  , by = .(FUNC_TYPE, ID_S)
][, gender := fifelse(ID_S == 1, "male", "female")] |>
  dcast.data.table(FUNC_TYPE ~ gender, value.var = "mean_salary") %>%
  .[
    , gender_diff := female - male
  ]






m <- feols(salary ~ is_not_male + is_not_male * FUNC_TYPE | age, data = df, cluster = ~HOSP_ID + FUNC_TYPE)
m1 <- feols(salary ~ is_not_male + is_not_male * FUNC_TYPE | age, data = df)

etable(m, m1)




models <- feols(
  c(salary, total_dots, n_work_days , visits_per_day, total_dots_per_visits, salary_per_dots) ~ is_not_male | age + HOSP_ID + FUNC_TYPE, 
  data = df, cluster = ~HOSP_ID + FUNC_TYPE
)

etable(models)
etable(models, tex = T, file = 'results/decomposition-basic-models.tex')


complex_models <- feols(
  c(salary, total_dots, n_work_days , visits_per_day, total_dots_per_visits, salary_per_dots) ~ is_not_male + log(n_work_days) + 
    log(n_work_weeks) + log(n_weekend_work_days+1) +log(cum_total_visits) + n_years + log(unique_patients) + 
    log(avg_patients_past_total_dots) + log(avg_patients_past_total_visits) +
    log(avg_patients_past_unique_doctors) + log(avg_patients_past_unique_icds) 
  | age + HOSP_ID + FUNC_TYPE, 
  data = df, 
  cluster = ~HOSP_ID + FUNC_TYPE
)

etable(complex_models)
etable(models, tex = T, file = 'results/decomposition-control-models.tex')




m <- feols(
  total_dots ~ is_not_male + log(n_visits) + log(visits_per_day) + log(n_work_days) + log(n_work_weeks) + log(n_weekend_work_days+1) +
    log(cum_total_visits) + n_years + log(unique_patients) + log(avg_patients_past_total_dots) + log(avg_patients_past_total_visits) +
    log(avg_patients_past_unique_doctors) + log(avg_patients_past_unique_icds) +
    wday_2 + wday_3 + wday_4 + wday_5 + wday_6 + wday_7
  | age + HOSP_ID + FUNC_TYPE,
  data = df, cluster = ~HOSP_ID+FUNC_TYPE
)
etable(m)




# Explorations ------------------------------------------------------------

#' Q1: 次專科與專科吸收效果

assign_main_func_type <- function(x) {
  
  if (stringr::str_starts(x, "A")) {
    return("02")
    
  } else if (stringr::str_starts(x, "B")) {
    return("03")
    
  } else if (stringr::str_starts(x, "C")) {
    return("04")
    
  } else if (stringr::str_starts(x, "F")) {
    return("82")
    
  } else if (x == "GA") {
    return("40")
    
  } else if (x == "HA") {
    return("06")
    
  } else {
    return(x)
    
  }
  
}



func_type_mapping_df <- data.table(FUNC_TYPE = unique(df$FUNC_TYPE))
func_type_mapping_df[, BIG_FUNC_TYPE := sapply(FUNC_TYPE, assign_main_func_type)]



df <- merge.data.table(df, func_type_mapping_df, by = c("FUNC_TYPE"), all.x = T)





m0 <- feols(
  salary ~ is_not_male,
  data = df
)


m01 <- feols(
  salary ~ is_not_male | age,
  data = df
)


m1 <- feols(
  salary ~ is_not_male | age + BIG_FUNC_TYPE,
  data = df,
  cluster = ~BIG_FUNC_TYPE
)


m11 <- feols(
  salary ~ is_not_male | age + FUNC_TYPE,
  data = df,
  cluster = ~FUNC_TYPE
)


m2 <- feols(
  salary ~ is_not_male | age + BIG_FUNC_TYPE + HOSP_ID,
  data = df,
  cluster = ~BIG_FUNC_TYPE+HOSP_ID
)


m21 <- feols(
  salary ~ is_not_male | age + FUNC_TYPE + HOSP_ID,
  data = df,
  cluster = ~FUNC_TYPE+HOSP_ID
)

m3 <- feols(
  salary ~ is_not_male | age + BIG_FUNC_TYPE + FUNC_TYPE + HOSP_ID,
  data = df,
  cluster = ~FUNC_TYPE+HOSP_ID
)


m4 <- feols(
  salary ~ is_not_male*FUNC_TYPE | age + BIG_FUNC_TYPE + FUNC_TYPE + HOSP_ID,
  data = df,
  cluster = ~FUNC_TYPE+HOSP_ID
)


etable(list(m0, m01, m1, m11, m2, m21, m3, m4))

