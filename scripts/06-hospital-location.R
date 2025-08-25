#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-08-26
#' - last_modified_at:
#'    - 2024-12-10: year-by-year to merge the hosp location info
#'    - 2025-04-09: add yearly firm characteristics e.g. doctor size
#'
#'
#' What does this file do?
#' =======================
#' - This script extracts the hospitals their location info
#'
#' What does this file take?
#' =========================
#' - Health-13
#'
#'
#' What does this file output?
#' ======================================
#' - `data/processed/hospital`
#'


# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)



# Setups ------------------------------------------------------------------

PIPELINE_NAME <- "new-hospital-loc"

# logger
source("R/logger.R")

log_info <- get_logger(name = PIPELINE_NAME, level = "INFO")
log_error <- get_logger(name = PIPELINE_NAME, level = "ERROR")




# Functions ---------------------------------------------------------------

find_nhi_hosp_file <- function(year) {
  
  roc_year <- fifelse(year > 1911, year - 1911, year)
  
  DATA_FOLDER <- "E:/H111235/data/PARQUET"
  
  target_files <- list.files(
    DATA_FOLDER,
    # keep only western doctor data
    pattern = sprintf("OST_RESMF%d", roc_year),
    full.names = T
  )
  
  return(target_files)
}




# Main --------------------------------------------------------------------



# old codes ---------------------------------------------------------------
# 
# 
# data_file <- find_nhi_hosp_file(2020)
# 
# df <- open_dataset(data_file) |>
#   rename_with(toupper) |>
#   select(
#     HOSP_ID, HOS, CITY, 
#     A_BED_ALL, DOC_00, DOC_01
#   ) |>
#   mutate(HOSP_ID = as.character(HOSP_ID)) |>
#   collect()



# new coes ----------------------------------------------------------------


# get all years
all_df_list <- list()
for (target_year in 2020:2000) {
  log_info(sprintf("processing year=%d", target_year))
  data_file <- find_nhi_hosp_file(target_year)
  if (target_year > 2016) {
    df <- open_dataset(data_file) |>
      rename_with(toupper) |>
      select(
        HOSP_ID, HOS, CITY,
        A_BED_ALL, # all beds since 2017
        O_BED_ALL, # open beds since 2017, before 2016 BED_ALL
        NUM_01,    # 日間照護人數
        EQU_01,    # 手術台
        EQU_03,    # num of clinic romms
        DOC_00,    # med staff size
        DOC_01    # med doctor size
      ) |>
      distinct() |>
      mutate(HOSP_ID = as.character(HOSP_ID)) |>
      mutate(year = target_year) |>
      collect()
  }else{
    df <- open_dataset(data_file) |>
      rename_with(toupper) |>
      select(
        HOSP_ID, HOS, CITY,
        A_BED_ALL = NULL, # all beds since 2017
        O_BED_ALL = BED_ALL, # open beds since 2017, before 2016 BED_ALL
        NUM_01,    # 日間照護人數
        EQU_01,    # 手術台
        EQU_03,    # num of clinic romms
        DOC_00,    # med staff size
        DOC_01    # med doctor size
      ) |>
      distinct() |>
      mutate(HOSP_ID = as.character(HOSP_ID)) |>
      mutate(year = target_year) |>
      collect()
  }
  
  
  all_df_list <- append(all_df_list, list(df))
}

df <- rbindlist(all_df_list, fill = T)


# Post-Processing ---------------------------------------------------------

# 1. public/private hospital

PUBLIC_CODES <- c(
  1:8, 21:28, 47
)

post_df <- df %>%
  mutate(is_private = fifelse(as.integer(HOS) %in% PUBLIC_CODES, 0, 1)) |>
  mutate(
    O_BED_ALL = as.numeric(gsub(",", "", O_BED_ALL)),
    DOC_00  = as.numeric(gsub(",", "", DOC_00)),
    DOC_01  = as.numeric(gsub(",", "", DOC_01))
  )


arrow::write_parquet(post_df, "data/processed/hosp-info/full-hospital-info-2020-2000.parquet")
# arrow::write_parquet(post_df, "data/processed/hosp-info/hospital-info-2020.parquet")











