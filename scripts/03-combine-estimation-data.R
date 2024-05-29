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


# Packages ------------------------------------------------------------------------------------

library(data.table)
library(arrow)



# Main ----------------------------------------------------------------------------------------

s <- Sys.time()

data_files <- list.files("data/processed/monthly-work-salary/", pattern = "*.parquet", full.names = T)

data_list <- lapply(data_files)

combined_df <- rbindlist(data_list)

e <- Sys.time()

print(e - s)


arrow::write_parquet(combined_df, "data/processed/latest-estimation-data.parquet")
