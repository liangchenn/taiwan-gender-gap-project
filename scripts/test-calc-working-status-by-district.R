library(data.table)
library(dplyr)
library(stringr)




# External HOSPITALs working status investigation data --------------------



df <- fread("data/external/hospital-working-status-data-2024.csv") |>
  rename(func_type_name = func_type) |>
  setDT()


melted_df <- melt.data.table(
  df, id.vars = c("hosp_code", "hosp_name", "year", "address", "func_type_name", "HOME_CITY_NAME"), variable.name = "time_category", value.name = "worked"
)

melted_df[, time_category := gsub("weekday_", "", time_category) |> as.integer()]
melted_df[, is_working := fifelse(worked == "N", 1, 0)]


melted_df[, weekday := time_category %% 7]
melted_df[, weekday := fifelse(weekday == 0, 7, weekday)]
melted_df[, period := fifelse(time_category <= 7, "morning", fifelse(time_category <= 14, "afternoon", "night"))]
table(melted_df$weekday)



# string post-processing --------------------------------------------------

# case 1: 台 --> 臺
melted_df[, HOME_CITY_NAME_UNIFIED := str_replace(HOME_CITY_NAME, "台", "臺")]








group_data <- melted_df[
  , .(
    working_prob = mean(is_working)
  )
  , by = .(HOME_CITY_NAME_UNIFIED, func_type_name, weekday, period)
]



# Taiwan City Code Data ---------------------------------------------------

city_df <- fread("data/external/taiwan-city-code.csv")

# case 1: 台 --> 臺
city_df[, HOME_CITY_NAME_UNIFIED := str_replace(city_name, "台", "臺")][, HOME_CITY := city]
target_city_df <- city_df[type==2015][, .SD, .SDcols = c("HOME_CITY", "HOME_CITY_NAME_UNIFIED")]







# Merging -----------------------------------------------------------------

merged_df <- merge.data.table(group_data, target_city_df, by = c("HOME_CITY_NAME_UNIFIED"), all.x = T)

merged_df <- merged_df[!is.na(HOME_CITY)]







# func-type mapping -------------------------------------------------------

func_type_mapping_table <- fread("data/external/func-type-code-map.txt")



result_df <- merge.data.table(merged_df, func_type_mapping_table, by = c("func_type_name"), all.x = T)

result_df[, label := sprintf("wday_%d_%s", weekday, period)]

dcasted_result_df <- dcast.data.table(result_df, HOME_CITY + FUNC_TYPE ~ label, value.var = 'working_prob')

fwrite(dcasted_result_df, "data/processed/district-functype-working-status/data-2024.csv")

