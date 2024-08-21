#' @README
#' -------
#'
#' What does this file do?
#' =======================
#' Preliminary inspection of the data to estimate gender salary gap.
#'
#'
#' What does this file output?
#' ===========================
#' - None, data in data/processed/...
#'



# Packages ------------------------------------------------------------------------------------
library(data.table)
library(arrow)
library(tidyverse)


# Setups --------------------------------------------------------------------------------------


# Functions -----------------------------------------------------------------------------------

# library
source("src/data-loader.R")

# custom

process_opdte_monthly <- function(dataset, year, month) {
    # validater
    validate_year_month(year, month)

    target_year <- as.integer(year)
    target_month <- as.integer(month)

    # main process
    df <- dataset %>%
        select(
            # identifiers
            FUNC_DATE, FUNC_TYPE, HOSP_ID, PRSN_ID,
            # metrics
            T_DOT, PART_DOT, TREAT_DOT
        ) %>%
        mutate(
            # NOTE: FUNC_DATE is in western YYYYMM format
            year = substr(FUNC_DATE, 1, 4) |> as.integer,
            month = substr(FUNC_DATE, 5, 6) |> as.integer
        ) %>%
        filter(
            # TODO: check if need and how to keep other year-month data
            year == target_year, month == target_month
        ) %>%
        group_by(year, month, HOSP_ID, PRSN_ID) %>%
        summarise(
            n_visits = n(),
            n_workdays = n_distinct(FUNC_DATE),
            total_treat_dots = sum(T_DOT),
        ) %>%
        collect %>% as.data.table
        
    return(df)
}

# Main ----------------------------------------------------------------------------------------

# (1) OPDTE data

data_list <- load_nhi_opdte_dataset(year=2020, month=1)
processed_data_list <- lapply(data_list, process_opdte_monthly)

df <- rbindlist(processed_data_list, fill = T)



# Testing -------------------------------------------------------------------------------------


