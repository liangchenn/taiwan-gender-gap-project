#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-08-14
#' - last_modified_at:
#'
#' A simple script to combine monthly data sets.
#'
#' What does this file do?
#' =======================
#' - Combined all target monthly estimation data sets
#'
#'
#'
#' What does this file take?
#' =========================
#' - Monthly estimation data stored in `data/processed/annual-estimation/`
#'
#'
#' What does this file output?
#' ======================================
#' - Dataset for descriptive statistics, and regression:
#'   - `data/processed/full-estimation-data.parquet`
#'
#'




# Setups ------------------------------------------------------------------

# (1) working directory

source("setup.R")

# WORKING_DIR_PATH <- fs::path("E:/H111235/liangcheng/gender-gap-new/")
#
# if (fs::dir_exists(WORKING_DIR_PATH)) {
#   setwd(WORKING_DIR_PATH)
#   message(sprintf("Successfully set the cwd to %s", WORKING_DIR_PATH))
# } else {
#   message(sprintf("%s not exists, please check the directory path.", WORKING_DIR_PATH))
# }


# (2) logger

PIPELINE_NAME <- "combine-annual-estimation"

log_info <- get_logger(name = PIPELINE_NAME, level = "INFO")


# Packages ------------------------------------------------------------------------------------

library(data.table)
library(arrow)




# Main ----------------------------------------------------------------------------------------

log_info("Start combining the annual estimation data")

TARGET_N_YEARS <- 20


s <- Sys.time()

data_files <- list.files("data/processed/annual-estimation/", pattern = "*.parquet", full.names = T)

data_list <- lapply(tail(data_files, TARGET_N_YEARS), arrow::read_parquet)

combined_df <- rbindlist(data_list)

e <- Sys.time()

print(e - s)


combined_df[, salary := ID1_AMT]

arrow::write_parquet(combined_df, "data/processed/full-estimation-data.parquet")

log_info("...Finished")
