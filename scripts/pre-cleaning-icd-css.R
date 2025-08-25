#' README
#' ======
#' 
#' What does this file do?
#' =======================
#' This script cleans up the ICD CSS category table
#' 
#' What does this file take?
#' =========================
#' - ICD CSS mapping table `data/external/icd-ccs-category.csv`
#' 
#' 
#' What does this file output?
#' ===========================
#' - `data/processed/icd-ccs-category.parquet`
#' 



# Packages ----------------------------------------------------------------

library(data.table)
library(dplyr)
library(arrow)




# data --------------------------------------------------------------------

icd_ccs_raw_df <- fread("data/external/icd-ccs-category.csv")

# 1. remove special character in ICD code and css category

icd_ccs_raw_df[, icd9 := gsub("\\.", "", icd9)]
icd_ccs_raw_df[, icd10 := gsub("\\.", "", icd10)]
icd_ccs_raw_df[, ccs := gsub("\\.", "", ccs)]


# 2. select necessary columns and split to icd9 and icd10 datasets

icd_10_data <- icd_ccs_raw_df[, distinct(.SD), .SDcols = c("icd10", "ccs")]
icd_9_data <- icd_ccs_raw_df[, distinct(.SD), .SDcols = c("icd9", "ccs")]

# 3. make the column name same as estimation data
icd_10_data[, ICD9CM_1 := icd10][, icd10 := NULL]
icd_9_data[, ICD9CM_1 := icd9][, icd9 := NULL]

# 4. combine 9 and 10 coded data and remove NA
full_ccs_data <- rbind(icd_10_data, icd_9_data)
full_ccs_data <- full_ccs_data[!is.na(ccs)]

arrow::write_parquet(full_ccs_data, "data/processed/icd-ccs-category.parquet")


