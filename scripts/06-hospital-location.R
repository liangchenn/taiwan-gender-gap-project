#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-08-26
#' - last_modified_at:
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

PIPELINE_NAME <- "hospital-loc"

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



data_file <- find_nhi_hosp_file(2020)


df <- open_dataset(data_file) |>
  rename_with(toupper) |>
  select(
    HOSP_ID, HOS, CITY, 
    A_BED_ALL, DOC_00, DOC_01
  ) |>
  mutate(HOSP_ID = as.character(HOSP_ID)) |>
  collect()



# Post-Processing ---------------------------------------------------------

# 1. public/private hospital

PUBLIC_CODES <- c(
  1:8, 21:28, 47
)

post_df <- df %>%
  mutate(is_private = fifelse(as.integer(HOS) %in% PUBLIC_CODES, 0, 1))


arrow::write_parquet(post_df, "data/processed/hosp-info/hospital-info-2020.parquet")











