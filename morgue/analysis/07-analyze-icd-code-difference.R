#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-06-28
#' - last_modified_at:
#' 
#' 
#' What does this file do?
#' =======================
#' - Analyze the ICD difference by male/female doctors
#' 
#' 
#' What does this file take?
#' =========================
#' - data in `data/processed/icd-distribution/`
#' 
#' 
#' What does this file output?
#' ======================================
#'
#' 



# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)
library(fixest)




# data --------------------------------------------------------------------


# estimation data
est_df <- open_dataset("data/estimation/western-main-func-type-with-exp-2016-2020.parquet") %>%
  filter(year == 2020) %>%
  as.data.table()

# icd distribution data
icd_df <- read_parquet("data/processed/icd-distribution/data-2020.parquet")



# merged data

df <- est_df %>%
  merge.data.table(icd_df, by = c("year", "month", "PRSN_ID"), all.x = T, all.y = F)

df[, gender := fifelse(ID_S == 1, "Male", "Female")]
df[, age := as.integer(lubridate::time_length(current_year - birth_year, unit = 'year'))]
df[, roc := fifelse(ID_ROC == 0, 1, 0)]
df[, is_not_male := fifelse(ID_S == 1, 0, 1)]




model <- feols(
  unique_icds ~ is_not_male | age + HOSP_ID + FUNC_TYPE,
  data = df,
  cluster = ~HOSP_ID + FUNC_TYPE
)


esttable(model)




# Distribution ------------------------------------------------------------


library(ggplot2)



jpeg("results/icd-diff-gender-hist.jpeg")
ggplot(df)+
  aes(x=unique_icds, group = gender, fill = gender)+
  geom_histogram(position = 'dodge')+
  theme_minimal()+
  ggtitle("Annual Unique ICDs given by Genders")
dev.off()

jpeg("results/icd-diff-gender-density.jpeg")
ggplot(df)+
  aes(x=unique_icds, colour = gender)+
  geom_density(alpha = 2)+
  theme_minimal()+
  ggtitle("Annual Unique ICDs given by Genders")
dev.off()













