#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-09-04
#' - last_modified_at: 
#'    - 2024-09-20: use the latest regression data without employers entries
#'    - 2024-09-25: change to run log regression
#'
#'
#' What does this file do?
#' =======================
#' - Decompositions of salary and dots
#' - Salary
#'   - n_work_days x n_visits_per_day x total_dots_per_visits x salary_per_dots
#'
#'
#' What does this file take?
#' =========================
#' - Estimation data `data/processed/regression-data.parquet`
#' - Estimation data without employer `data/processed/employee-regression-data.parquet`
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

# DATA_FILE <- "data/processed/regression-data.parquet"

DATA_FILE <- "data/processed/full-regression-data.parquet"


# Functions ---------------------------------------------------------------

get_cluster_setting <- function(fe) {
  
  if (fe == " | age + HOSP_ID") {return("~HOSP_ID")}
  else if (fe == " | age + FUNC_TYPE") {return("~FUNC_TYPE")}
  else if (fe == " | age + FUNC_TYPE + HOSP_ID") {return("~HOSP_ID+FUNC_TYPE")}
  else if (fe == " | age + HOSP_ID + FUNC_TYPE") {return("~HOSP_ID+FUNC_TYPE")}
  else {return(NULL)}
  
}


# Main --------------------------------------------------------------------

raw_df <- read_parquet(DATA_FILE)


df <- as.data.table(raw_df)

df[, visits_per_day := n_visits / n_work_days]
df[, total_dots_per_visits := total_dots / n_visits]
df[, salary_per_visits := salary / n_visits]
df[, salary_per_dots := salary / total_dots]




# Regressions -------------------------------------------------------------


outcomes <- "c(salary, total_dots, n_work_days, visits_per_day, total_dots_per_visits, salary_per_visits, salary_per_dots)"

# outcomes <- "c(log(salary), log(total_dots), log(n_work_days),
# log(visits_per_day), log(total_dots_per_visits), log(salary_per_visits), log(salary_per_dots))"


models <- c(
  # base
  " ~ is_not_male",
  
  # working status and experience
  " ~ is_not_male + 
  log(cum_total_visits) + log(unique_icds) + n_years",
  
  # patients info
  " ~ is_not_male +
    log(cum_total_visits) + n_years + log(avg_patients_past_total_dots) + log(avg_patients_past_total_visits) +
    log(avg_patients_past_unique_doctors) + log(avg_patients_past_unique_icds)"
)

fes <- c(
  "",
  " | age",
  " | age + HOSP_ID",
  " | age + FUNC_TYPE",
  " | age + HOSP_ID + FUNC_TYPE"
)


fmlas_table <- expand.grid(outcome=outcomes, model=models, fe=fes) |> as.data.table()
fmlas_table[, fmla := paste0(outcome, model, fe)]


fmlas_table[, cluster := "~PRSN_ID"]



model_list <- list()

for (i in 1:nrow(fmlas_table)) {
  
  fmla <- fmlas_table$fmla[i]
  cluster <- fmlas_table$cluster[[i]]
  
  print(sprintf("...estimating %d-th fmla", i))
  print('...')
  
  tmpmodel <- feols(as.formula(fmla), data = df, cluster = cluster)
  
  model_list[[i]] <- tmpmodel
  
  rm(tmpmodel); gc()
}



for (i in 1:(length(model_list))) {

  etable(model_list[[i]], file = "results/decomp-full-outcomes.txt", tex = F)
  etable(model_list[[i]], file = "results/decomp-full-outcomes.tex", tex = T)
  # print(etable(model_list[[i]]))
  
}


# EDA ---------------------------------------------------------------------

hosp_data <- arrow::read_parquet("data/processed/hosp-info/hospital-info-2020.parquet")

target_hospitals <- hosp_data |>
  select(HOSP_ID, is_private) |>
  distinct()


minimal_fmla <- fmlas_table$fmla[1]
basic_fmla <- fmlas_table$fmla[13]
complex_fmla <- fmlas_table$fmla[15]

# 1. public v.s. private

target_df <- df |>
  inner_join(target_hospitals, by = c("HOSP_ID")) |>
  as.data.table()


uniqueN(target_df$HOSP_ID) / uniqueN(df$HOSP_ID)


minimal_public <- feols(as.formula(minimal_fmla), data = target_df[is_private==0])
minimal_private <- feols(as.formula(minimal_fmla), data = target_df[is_private==1])

basic_public  <- feols(as.formula(basic_fmla), data = target_df[is_private==0], cluster = ~HOSP_ID+FUNC_TYPE)
basic_private <- feols(as.formula(basic_fmla), data = target_df[is_private==1], cluster = ~HOSP_ID+FUNC_TYPE)

complex_public  <- feols(as.formula(complex_fmla), data = target_df[is_private==0], cluster = ~HOSP_ID+FUNC_TYPE)
complex_private <- feols(as.formula(complex_fmla), data = target_df[is_private==1], cluster = ~HOSP_ID+FUNC_TYPE)

m <- feols(as.formula(complex_fmla), data = target_df[HOS==35], cluster = ~HOSP_ID+FUNC_TYPE)


etable(minimal_public, minimal_private, tex = T, file = "results/employee-public-private-regressions.tex")
etable(basic_public, basic_private, tex = T, file = "results/employee-public-private-regressions.tex")
etable(complex_public, complex_private, tex = T, file = "results/employee-public-private-regressions.tex")


etable(m)



# formulas

fmla <- "c(salary, total_dots, n_work_days, visits_per_day, total_dots_per_visits, salary_per_visits, salary_per_dots) ~ 
is_not_male * is_private +
log(cum_total_visits) + n_years + log(unique_patients) + log(avg_patients_past_total_dots) + log(avg_patients_past_total_visits) +
log(avg_patients_past_unique_doctors) + log(avg_patients_past_unique_icds) + is_private | age + FUNC_TYPE + HOSP_ID"

m0 <- feols(as.formula(fmla), data = target_df, cluster = ~HOSP_ID+FUNC_TYPE)
m1 <- feols(as.formula(fmla), data = target_df[is_private == 0], cluster = ~HOSP_ID+FUNC_TYPE)
m2 <- feols(as.formula(fmla), data = target_df[is_private == 1], cluster = ~HOSP_ID+FUNC_TYPE)

etable(m0)
etable(m, mm, tex = T, file = 'results/public-private-regressions')


# Testing -----------------------------------------------------------------

etable(model_list[[1]])
etable(model_list[[7]])
etable(model_list[[10]])
etable(model_list[[13]])



ms <- feols(
  as.formula("c(salary, total_dots, visits_per_day, total_dots_per_visits, salary_per_visits, salary_per_dots) ~ is_not_male | age + HOSP_ID + FUNC_TYPE"), 
  data = df,
  cluster = NULL
)

etable(ms)

