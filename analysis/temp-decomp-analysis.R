#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2025-01-20
#' - last_modified_at:
#'   - 
#'
#'
#' What does this file do?
#' =======================
#' - Run AKM analysis for residuals
#'
#' What does this file take?
#' =========================
#' - 
#'
#'
#' What does this file output?
#' ======================================
#' - 



# Packages ----------------------------------------------------------------

library(data.table)
library(dplyr)
library(arrow)



# Main --------------------------------------------------------------------

files <- list.files(path = "data/processed/new-decomp/year=2020/", full.names = T)

combined_df <- arrow::open_dataset(files) |>
  collect()
setDT(combined_df)

tmpdf <- head(combined_df, 100)
combined_df[, uniqueN(PRSN_ID), by = is_not_male]

tmpdf[, tmp := total_func_residual_dots / n_cases]













