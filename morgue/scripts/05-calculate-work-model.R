#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-06-06
#' - last_modified_at:
#' 
#' 
#' What does this file do?
#' =======================
#' - Combine monthly data to annual data
#' - Convert dates to weekday
#' - Cluster doctors into K types of working model given their work dates
#' 
#' 
#' What does this file take?
#' =========================
#' - date, PRSN_ID data in `data/raw/workdates/year={}/month={}/day={}/*.parquet`
#' 
#' 
#' What does this file output?
#' ======================================
#' - labelled data in `data/processed/work-model/`
#'   - year, PRSN_ID, cluster_label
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


# (2) script logger

source("R/logger.R")

LOG_FILE <- sprintf("log/create-workdates-%s.log", Sys.Date())

log_info <- get_logger(name_ = "workdates", logfile_ = LOG_FILE, level_ = "INFO")
log_error <- get_logger(name_ = "workdates", logfile_ = LOG_FILE, level_ = "ERROR")


# Packages ----------------------------------------------------------------

library(data.table)
library(dplyr)
library(arrow)
library(lubridate)



# Functions & Parameters --------------------------------------------------



# Main --------------------------------------------------------------------

start_year <- 2020
end_year <- 2016

target_years <- start_year:end_year


for (target_year in target_years) {
  
  log_info(sprintf("Start process for year %d", target_year))
  
  data_folder <- sprintf("data/raw/workdates/year=%d/", target_year)
  output_file <- sprintf("data/processed/workdates/workdate-data-%d.parquet", target_year)
  
  if (fs::file_exists(output_file)) {
    log_info(sprintf("...year %d processed file already exists, proceed to next year", target_year))
    next
  }
  
  files <- list.files(data_folder, pattern = "*.parquet", recursive = T, full.names = T)
  log_info(sprintf("...found %d files for year %d", length(files), target_year))
  
  # main process
  tryCatch(
    {
      
      data_list <- lapply(files, arrow::read_parquet)
      
      df <- rbindlist(data_list) %>% distinct()
      setDT(df)
      
      # converting
      log_info("...converting date to lubridate object")
      df[, date := lubridate::ymd(FUNC_DATE)]
      log_info("...done")
      
      log_info("...appending date infos")
      df[, `:=`(
        year = year(date),
        month = month(date),
        isoweek = isoweek(date),
        weekday = wday(date)
      )]
      log_info("...done")
      
      # filtering
      log_info("...filter for target year")
      target_df <- df[year == target_year]
      log_info("...done")
      
      # aggregating
      log_info("...aggregating data")
      target_df[, yesno := 1]
      group_df <- target_df[
        , .(
          counts = sum(yesno, na.rm = T)
        ),
        by = .(year, PRSN_ID, weekday)
      ][, total_counts := sum(counts), by = .(year, PRSN_ID)] %>%
        .[, work_probs := counts / total_counts]
      log_info("...done")
      
      
      arrow::write_parquet(group_df, output_file)
      log_info(sprintf("Successfully save %d data to %s", target_year, output_file))
      
      
    }, error = function(err) {
      
      log_error(sprintf("...Error occurred for %d: %s", target_year, err))
      
    }, finally = {
      # release unused memory
      if (exists("data_list")) {
        rm(data_list)
      }
      if (exists("df")) {
        rm(df)
      }
      gc()
    }
  ) # end of try catch

  
} # end of year for loop




# Testing -----------------------------------------------------------------

# DATA_FOLDER <- "data/raw/workdates/year=2020/"
# 
# files <- list.files(DATA_FOLDER, pattern = "*.parquet", recursive = T, full.names = T)
# 
# data_list <- lapply(files, arrow::read_parquet)
# 
# df <- rbindlist(data_list) %>% distinct()
# str(df)
# 
# 
# s = Sys.time()
# df[, date := lubridate::ymd(FUNC_DATE)]
# e = Sys.time()
# print(e - s)
# 
# s = Sys.time()
# df[, `:=`(
#   year = year(date),
#   month = month(date),
#   isoweek = isoweek(date),
#   weekday = wday(date)
# )]
# e = Sys.time()
# 
# 
# print(e - s)
# 
# 
# target_df <- df[year == 2020]
# 
# target_df[, yesno := 1]
# 
# 
# 
# group_df <- target_df[
#   , .(
#     counts = sum(yesno, na.rm = T)
#   ),
#   by = .(year, PRSN_ID, weekday)
# ][, total_counts := sum(counts), by = .(year, PRSN_ID)] %>%
#   .[, work_probs := counts / total_counts]
# 
# 
# 
# group_dcast_df <- dcast(
#   group_df,
#   PRSN_ID + total_counts ~ weekday, 
#   value.var = "work_probs",
#   fill = 0
# )
# 
# 
# 
# anyDuplicated(df)
# 
# 
# group_dcast_df[, std_total := (total_counts / 366)]



# est_df <- arrow::read_parquet("data/processed/latest-estimation-data.parquet")
# user_df <- est_df[PRSN_ID == 'bapledqlkgmf']

# 
# dcast_matrix <- group_dcast_df[, 3:10]
# 
# 
# 
# 
# res <- kmeans(dcast_matrix, centers = 5)
# 
# wss <- list()
# for (k in 1:20) {
#   
#   res <- kmeans(dcast_matrix, centers = k)
#   
#   wss[[k]] <- res$tot.withinss
#   
# }
# 
# plot(1:20, wss, 'o-')


