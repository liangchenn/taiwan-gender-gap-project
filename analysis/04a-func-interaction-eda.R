#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-09-30
#' - last_modified_at: 
#'
#'
#' What does this file do?
#' =======================
#' - Explore gender gap between func types
#' - Calculate the coefficients and FEs of each func type
#'
#'
#' What does this file take?
#' =========================
#' - Estimation data `data/processed/full-regression-data.parquet`
#'
#' What does this file output?
#' ======================================
#' - 



# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)
library(fixest)
library(stringr)
library(ggplot2)



# Setups ------------------------------------------------------------------

DATA_FILE <- "data/processed/full-regression-data.parquet"



# Main --------------------------------------------------------------------

raw_df <- arrow::read_parquet(DATA_FILE)




# Estimation --------------------------------------------------------------
model_minimal <- feols(
  salary ~ is_not_male | age + FUNC_TYPE ,
  data = raw_df,
  cluster = ~FUNC_TYPE
)

model_basic <- feols(
  salary ~ is_not_male + is_not_male*FUNC_TYPE | age + FUNC_TYPE ,
  data = raw_df,
  cluster = ~FUNC_TYPE
)

model_basic_log <- feols(
  log(salary) ~ is_not_male + is_not_male*FUNC_TYPE | age + FUNC_TYPE ,
  data = raw_df,
  cluster = ~FUNC_TYPE
)





etable(model_minimal, model_basic, model_basic_log)




coef_table <- data.table(
  varname = coef(model_basic_log) %>% attr('name'),
  coef = coef(model_basic_log),
  se = se(model_basic_log),
  nobs = model_basic_log$nobs
)
coef_table[, func_type := str_extract(varname, "FUNC_TYPE(.*)", group = 1)]
coef_table[, mean_gap := .SD[varname=='is_not_male', coef]]
coef_table[, mean_gap_se := .SD[varname=='is_not_male', se]]
coef_table[, overall_gap := coef + mean_gap]


fe_table_log <- data.table(
  func_type = fixef(model_basic_log)$FUNC_TYPE %>% attr('name'),
  log_fe = fixef(model_basic_log)$FUNC_TYPE
)


fe_table <- data.table(
  func_type = fixef(model_basic)$FUNC_TYPE %>% attr('name'),
  raw_fe = fixef(model_basic)$FUNC_TYPE
)


final_table <- coef_table |>
  left_join(fe_table_log, by = c("func_type")) |>
  left_join(fe_table, by = c("func_type"))


fwrite(final_table, "results/fixed-effect-coef-table.csv")



coefplot(model_minimal)


fixef(model_basic_log)$FUNC_TYPE



ggplot(coef_table[!is.na(func_type)])+
  aes(x=func_type, y=overall_gap)+
  geom_point()+
  geom_errorbar(aes(ymin=overall_gap - 1.96*se, ymax=overall_gap + 1.96*se))
  







