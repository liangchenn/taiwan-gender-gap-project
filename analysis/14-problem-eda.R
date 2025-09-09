#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-05-22
#' - last_modified_at:
#'
#'
#' What does this file do?
#' =======================
#' - Explore the data based on problems and feedbacks
#'
#' - 1. full-time, NHI fully recorded doctors
#'   - visit, work day distribution --> 觀察比較極端的 observation 實際工作情形
#'   - conditional on 今年全職，未來十年也是全職的機率
#'   - conditional on 今年的科別看未來同一科別（初始年使用主要科別，if 好定義）
#'     - 也先看一個醫生在一年中科別的 distribution （科別數、比較細的科別）
#'
#' - 2. 女性去的醫療院所與男的差異究竟為何？
#'   - case 的 firm fixed effect as outcome ~ firm or individual covariates
#'
#' - 3.
#'
#'
#' What does this file take?
#' =========================
#' - full regression data
#'
#'
#' What does this file output?
#' ======================================
#' -


# Setup ---------------------------------------------------------------------------------------

source("setup.R")



# Packages ------------------------------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)
library(ggplot2)



# Functions -----------------------------------------------------------------------------------

find_opdte_file_by_year <- function(year) {

  # data location
  # DATA_FOLDER <- "E:/H111235/data/PARQUET/"
  DATA_FOLDER <- file.path(Sys.getenv("ROOT"), "data", "parquet")

  # year conversion
  roc_year <- fifelse(year < 1911, year, year - 1911)

  # file pattern
  file_pattern <- sprintf("OPDTE%d", roc_year)

  # path for western doctor
  opdte_files <- list.files(DATA_FOLDER, pattern = file_pattern, full.names = T)
  opdte_files <- opdte_files[str_detect(opdte_files, pattern = "10_0.parquet")]

  return(opdte_files)
}


# Main ----------------------------------------------------------------------------------------

raw_df <- arrow::read_parquet("data/processed/full-regression-data.parquet")
setDT(raw_df)

# 1. visit and work day distribution ----------------------------------------

output_dir <- file.path("data/output/distributions/")
if (!fs::dir_exists(output_dir)) {fs::dir_create(output_dir)}

# 1-1. distribution plots
# NOTE: check with the variable names: total_visits, work_days

ggplot(raw_df)+
  aes(x=total_visits)+
  geom_histogram()+
  labs(x = "total visits (per month)", y = "counts")+
  ggtitle("Doctors' Monthly Visits Distribution")
ggsave(file.path(output_dir, "monthly-visits-hist.jpeg"))


ggplot(raw_df)+
  aes(x=work_days)+
  geom_histogram()+
  labs(x = "work days (per month)", y = "counts")+
  ggtitle("Doctors' Monthly Work Day Distribution")
ggsave(file.path(output_dir, "monthly-work-day-hist.jpeg"))


# 1-2. Exploration on those who have extreme visits or work days

target_prsn_ids <- raw_df[total_visits > quantile(total_visits, 0.99)]$PRSN_ID |> unique()

# draw some cases
target_doctor_df <- raw_df[PRSN_ID %in% head(target_prsn_ids)]

#TODO: do some exploration on target_doctor_df
#NOTE: e.g. what's func-type, hosp, area?


# 1-3. 未來全職機率  P(full time in k year | currently full time)
#TODO: check if the var name is `work_days`


FT_DAYS_PER_MONTH_THRESHOLD <- 1 # 一個月工作幾天才算全職，預設 >=1 即可
FT_MONTHS_PER_YEAR_THRESHOLD <- 12 # 一年工作幾個月算全職年，預設 12 個月都有工作

# build (PRSN_ID, year, is_ft_year) info
df_month <- copy(raw_df)[, is_ft_month := as.integer(work_days >= FT_DAYS_PER_MONTH_THRESHOLD)]
df_year <- dt_month[, .(
  months       = .N,
  ft_months    = sum(is_ft_month, na.rm = TRUE),
  work_days_y  = sum(work_days, na.rm = TRUE),
  total_visits_y = sum(total_visits, na.rm = TRUE),
  total_dots_y   = sum(total_dots, na.rm = TRUE)
), by = .(PRSN_ID, year)]
df_year[, is_ft_year := as.integer(ft_months >= FT_MONTHS_PER_YEAR)]

# append k-th working year for each PRSN_ID (doctor)
df_year[order(year), start_year := year[which(is_ft_year == 1)][1], by = .(PRSN_ID)] # define first full-time year
df_year[, k := year - start_year]


# group by k and calc. the prob of being full-time

target_ids <- df_year[k == 0]$PRSN_ID |> unique()
target_agg_df <- df_year[
  (k >= 0) & (k <= 10) & (PRSN_ID %in% target_ids)
  , .(
    #NOTE: here fixes the first year full-time cohort, and observe them over k years
    full_time_counts = sum(is_ft_year, na.rm = TRUE),
    total_counts = length(target_ids)
  )
  , by = .(k)
]

target_agg_df[, full_time_prob := full_time_counts / total_counts]

#TODO: bring out the csv and make plot
fwrite(target_agg_df, "data/output/distributions/full-time-prob.csv")

#TODO: plots
ggplot(target_agg_df)+
  aes(x=k, y=full_time_prob)+
  geom_line()+
  labs(x="k (Years)", y="Pr(Full Time)", title="Probability of Full Time Employment Over Time")
ggsave(file.path("data/output/distributions", "full-time-probability-over-time.jpeg"))


# 1-4. FUNC_TYPE distribution

# unique func-types distribution
func_agg_df <- raw_df[
  , .(
    unique_func_types = uniqueN(FUNC_TYPE)
  )
  , by = .(PRSN_ID, year)
]

ggplot(func_agg_df)+
  aes(x=unique_func_types)+
  labs(x="N of Specialty (per year)", y="counts")+
  ggtitle("Unique Specialty per Year Distribution")
ggsave(file.path(output_dir, "unique-specialty-dist.jpeg"))



# 2. 男女性醫師醫療院所差異 ---------

#TODO: need to think about what hosp characteristics we need to use
#NOTE: we already use bed size, staff size, and run regression of firm FE outcome ~ these Xs

#NOTE: skip for now



# 3. 專屬於醫師的 total dots ---------

rm(list = ls()); gc()

#' NOTE:
#' currently total dots would include other staffs' contribution (e.g. nursing, examing services)
#' so here we want first examine will same treatment's dots vary a lot in different hosp or area


#TODO: conditaion on same FUNC_TYPE, see dots distribution on "same" treatment (OP code 診療項目)
#NOTE: This will require you to directly use the raw visit-level OPDTE data

TARGET_YEAR <- 2020
TARGET_FUNC_TYPE <- '...'
TARGET_ICD_OP_CODE <- '...'

opdte_files <- find_opdte_file_by_year(TARGET_YEAR)

opdte_df <- arrow::open_dataset(opdte_files) |>
  filter(ICD_OP_CODE1 == TARGET_ICD_OP_CODE) |>
  filter(FUNC_TYPE == TARGET_FUNC_TYPE)

target_average_treament_df <- opdte_df |>
  group_by(HOSP_ID, CITY, FUNC_TYPE) |>
  summarise(
    average_total_dots = mean(T_DOT, na.rm = T),
    average_treat_dots = mean(TREAT_DOT, na.rm = T),
    average_diag_dots = mean(DIAG_DOT, na.rm = T)
  ) |>
  collect() |>
  as.data.table()

#TODO: plot the distribution of the average dots of different treatment
ggplot(target_average_treament_df)+
  aes(x=average_total_dots)+
  geom_histogram()+
  labs(x="average total dots", y="counts")+
  ggtitle(sprintf("Average Total Dots of Treatment = %s", TARGET_ICD_OP_CODE))
ggsave(file.path("data/output/distributions", sprintf("treament-%s-total-dots-dist.jpeg", TARGET_ICD_OP_CODE)))


