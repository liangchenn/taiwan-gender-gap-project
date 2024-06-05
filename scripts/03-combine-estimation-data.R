#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-05-29
#' - last_modified_at:
#'
#' A simple script to combine monthly data sets.
#'
#' What does this file do?
#' =======================
#' - Combined all available monthly estimation data sets
#'
#'
#'
#' What does this file take?
#' =========================
#' - Monthly estimation data stored in `data/processed/monthly-work-salary/`
#'
#'
#' What does this file output?
#' ======================================
#' - Dataset for descriptive statistics, and regression:
#'   - `data/processed/latest-estimation-data.parquet`
#'


# Setups ------------------------------------------------------------------

# (1) working directory

WORKING_DIR_PATH <- fs::path("E:/H111235/liangcheng/gender-gap/")

if (fs::dir_exists(WORKING_DIR_PATH)) {
  setwd(WORKING_DIR_PATH)
  message(sprintf("Successfully set the cwd to %s", WORKING_DIR_PATH))
} else {
  message(sprintf("%s not exists, please check the directory path.", WORKING_DIR_PATH))
}



# Packages ------------------------------------------------------------------------------------

library(data.table)
library(arrow)

# (1) working directory

WORKING_DIR_PATH <- fs::path("E:/H111235/liangcheng/gender-gap/")

if (fs::dir_exists(WORKING_DIR_PATH)) {
  setwd(WORKING_DIR_PATH)
  message(sprintf("Successfully set the cwd to %s", WORKING_DIR_PATH))
} else {
  message(sprintf("%s not exists, please check the directory path.", WORKING_DIR_PATH))
}



# Main ----------------------------------------------------------------------------------------

s <- Sys.time()

data_files <- list.files("data/processed/monthly-work-salary/", pattern = "*.parquet", full.names = T)

data_list <- lapply(data_files, arrow::read_parquet)

combined_df <- rbindlist(data_list)

e <- Sys.time()

print(e - s)


arrow::write_parquet(combined_df, "data/processed/latest-estimation-data.parquet")






# Testing -----------------------------------------------------------------

validate_df <- combined_df[
  , .(.N), by = .(year, month, HOSP_ID, FUNC_TYPE, PRSN_ID)
]

validate_df[N != 1]

all(validate_df$N==1)










