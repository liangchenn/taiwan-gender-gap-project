#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2025-05-21
#' - last_modified_at:
#'   - 
#'
#' What does this file do?
#' =======================
#' - 
#'
#'
#' What does this file take?
#' =========================
#' - full regression data `data/processed/full-regression-data.parquet`
#' - firm level information
#'   - `data/processed/hosp-info/`
#'   - `data/processed/hospital-info-patch/`: {n of funcs, average doc age}
#'
#'
#' What does this file output?
#' ======================================
#' - 
#' 



# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)


# Dataset -----------------------------------------------------------------

PANEL_DATA_FILE <- "data/processed/full-regression-data.parquet"

HOSPITAL_INFO_FILE <- "data/processed/hosp-info/full-hospital-info-2020-2000.parquet"


# Main --------------------------------------------------------------------

df <- arrow::read_parquet(PANEL_DATA_FILE)

hosp_df <- arrow::read_parquet(HOSPITAL_INFO_FILE)



agg_df_from_panel <- df[, total_dots := as.numeric(total_dots)][
  , .(
    n_docs = uniqueN(PRSN_ID),
    avg_total_points = sum(total_dots)
  )
  , by = .(HOSP_ID, year)
]


TID = '600237877'
TYEAR = 2020

agg_df_from_panel[HOSP_ID == TID][year == TYEAR]
hosp_df[HOSP_ID == TID][year == TYEAR]

unique_hosp_ids_from_panel <- unique(agg_df_from_panel$HOSP_ID)
unique_hosp_ids_from_info <- unique(hosp_df$HOSP_ID)


mean(unique_hosp_ids_from_panel %in% unique_hosp_ids_from_info)


all(is.integer(df$total_dots))


# Check if missing hospital has less total points
hosp_check_df <- copy(hosp_df[, distinct(.SD), .SDcols = c("HOSP_ID")])[, is_in_hosp_info := 1]



merged_df <- agg_df_from_panel |>
  left_join(hosp_check_df, by = c("HOSP_ID")) |>
  mutate(is_in_hosp_info = ifelse(is.na(is_in_hosp_info), 0, 1))


setDT(merged_df)


merged_df[, .(N = sum(avg_total_points)), by = .(is_in_hosp_info)][, total := sum(N)][, ratio := N / total] -> res
print(res)

