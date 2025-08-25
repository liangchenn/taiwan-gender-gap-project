#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-08-19
#' - last_modified_at: 
#'
#'
#' What does this file do?
#' =======================
#' - Explore on how different the working pattern between doctors
#' 
#' - 2024-08-26
#'    - Do FUNC_TYPES' working patterns differ a lot? 
#'
#'
#' What does this file take?
#' =========================
#' - OPDTE clinical records data at `data/raw/OPDTE/year=yyyy/data.parquet`
#'
#'
#' What does this file output?
#' ======================================
#' - 




# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)
library(ggplot2)
library(lubridate)


# Setups ------------------------------------------------------------------





# Main --------------------------------------------------------------------


df <- open_dataset("data/raw/OPDTE/year=2020/data.parquet") |>
  as.data.table() |>
  collect()

df[
  , date := lubridate::ymd(FUNC_DATE)
][
  , `:=`(
    wday = wday(date, week_start = 1)
  )
]


# weekday visits distribution

group_df <- df[
  , .(
    n_visits = sum(n_visits, na.rm = T),
    total_dots = sum(total_dots, na.rm = T),
    unique_doctors = uniqueN(PRSN_ID),
    n_days = uniqueN(FUNC_DATE)
  )
  , by = .(wday)
][
  , `:=`(
    n_visits_per_doctors = n_visits / unique_doctors,
    total_dots_per_doctors = total_dots / unique_doctors
  )
]




library(ggplot2)


ggplot(est_data |> head(1000))+
  aes(x=total_dots, y=salary)+
  geom_jitter()







fes <- fixef(all_models[[1]])
attributes(fes)


fes$FUNC_TYPE

