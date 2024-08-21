#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-08-14
#' - last_modified_at:
#'
#'
#' What does this file do?
#' =======================
#' - Append experience information to each PRSN_ID
#' - Define experience with:
#'    - cumulative total dots, visits, years of working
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
#' - `data/processed/experience/`
#'
#'


# Packages ----------------------------------------------------------------

library(arrow)
library(data.table)
library(dplyr)




# Functions ---------------------------------------------------------------

process_single_year <- function(filepath) {
  
  target_data <- arrow::open_dataset(filepath) %>%
    group_by(PRSN_ID, birth_year, year) %>%
    summarise(
      total_dots = sum(total_dots, na.rm = T),
      total_visits = sum(n_visits, na.rm = T)
    ) %>%
    collect()
  
  
  return(target_data)
  
}










# Main --------------------------------------------------------------------

files <- list.files("data/processed/annual-estimation/", full.names = T)


s <- Sys.time()
data_list <- lapply(files, process_single_year)
e <- Sys.time()



df <- rbindlist(data_list)

cumulative_df <- df %>%
  mutate(yesno = 1) %>%
  group_by(PRSN_ID, birth_year) %>%
  arrange(year) %>%
  mutate(
    cum_total_dots = cumsum(total_dots / 1e4) |> lag(),
    cum_total_visits = cumsum(total_visits) |> lag(),
    n_years = cumsum(yesno) |> lag()
  ) %>%
  as.data.table()




output_filepath <- "data/processed/cumulative-work-experience-data-2000-2020.parquet"


arrow::write_parquet(cumulative_df, output_filepath)




# Merge with estimation data ----------------------------------------------

estimation_data <- arrow::open_dataset("data/processed/latest-estimation-data.parquet")
experience_data <- arrow::open_dataset("data/processed/cumulative-work-experience-data-2000-2020.parquet") |>
  select(year, PRSN_ID, cum_total_dots, cum_total_visits, n_years)


merged_data <- estimation_data |>
  left_join(experience_data, by = c("year", "PRSN_ID")) |>
  collect()

arrow::write_parquet(merged_data, "data/processed/latest-estimation-data-with-exp-2016-2020.parquet")



