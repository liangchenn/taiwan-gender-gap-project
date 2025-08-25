library(data.table)
library(rlang)
library(stringr)
library(dplyr)
library(arrow)


# GLOBAL SETTINGs -----------------------------------------
ROOT <- Sys.getenv("ROOT")
parquet_folder <- file.path(ROOT, "data", "parquet")
schema_path <- file.path(ROOT, "arrow_schema.csv")

Sys.setenv(SCHEMA_PATH = schema_path)
Sys.setenv(ARROW_PATH = parquet_folder)

# Fix the arrow schema ----------------------------------------------

get_supposed_type <- function(value){

  #Takes a value from the error message and try to guess what type the column should be to contain it

  #binary: have non-alnum
  if(str_detect(value, "[^a-zA-Z0-9.]+")){return("binary")}
  #double: have dot but no alpha
  if(str_detect(value, "\\.") & !str_detect(value, "[^0-9.]+")){return("float64")}
  #default is string
  return("utf8")

}


add_schema_rule <- function(column_name_list, value_type_list, remove_dup = TRUE, message = ""){

  #add a schema rule to the disk schema rule list that fix_schema can use

  if(length(column_name_list) != length(value_type_list)){stop("Length don't match, please provide type for each variable.")}

  for(i in 1:length(column_name_list)){
    column_name <- column_name_list[i]
    value_type <- value_type_list[i]

    schema_path <- Sys.getenv("SCHEMA_PATH")
    if(file.exists(schema_path)){
      schema_fix <- fread(schema_path)
      if(remove_dup){schema_fix <- schema_fix[col_name != column_name]}
    } else {schema_fix <- data.table()}

    schema_fix <- schema_fix %>% rbind(data.table(col_name = column_name, type = value_type), fill = TRUE)
    schema_fix %>% fwrite(schema_path)

    message(paste("Changing the type of",column_name, "to", value_type, message))

  }

}

parse_csv_for_arrow_file <- function(path){

  #call the add_schema_rule if there's an error to the head, which means arrow can't handle the value

  #TODO: through an error if unexpected error mesage come out

  if(!str_ends(path, "(?i)csv|parquet|tsv")){warning(path, "does not have a familiar format...")}

  dt <- open_dataset_fix_sch(path)
  message <- tryCatch(head(dt), error = function(e) e)$message
  if(is.null(message)){return(0)} #nothing is wrong
  column <- as.numeric(str_remove_all(str_extract(message, "#(\\d+)"), "#")) + 1 #arrow count from 0, not 1........
  column_name <- dt$schema[[column]]$name
  column_type <- dt$schema[[column]]$type$name
  value <- str_remove_all(str_extract(message, "value .*"), paste0(" |value|'|", '"')) #double quote can only be in single quote
  if(!is.na(value)){
    value_type <- get_supposed_type(value)
    add_schema_rule(column_name, value_type, message = paste("because", column_type, "can't handle", value)) #add the schema rule
  }


  return(1)
}


parse_csv_for_arrow <- function(folder){

  #go through a whole folder and try to see if arrow can handle it, add schema rules accordingly

  error_count <- 1

  while(error_count != 0){
    message("Starting a new round.")
    error_count <- 0
    for(path in list.files(folder, full.names = TRUE)){
      error <- parse_csv_for_arrow_file(path)
      error_count <- error_count +error

    }
    message(error_count, " scheme changed.")
  }

  message("All done.")
}

#change column type based on schema info
fix_scheme <- function(sch){

  #fix the scheme using the rules from parse_csv_arrow, or user provided (like mergeing columns)

  scheme_table <-data.table()

  #find names of scheme
  for(i in 1:length(sch)){
    f_name <- sch[[i]]$name
    f_type <- sch[[i]]$type$name
    scheme_table <- scheme_table %>% rbind(data.table(name = f_name, type = f_type, index = i))
  }

  if(file.exists(Sys.getenv("SCHEMA_PATH"))){
    schema_fix <- fread(schema_path)
    if(sch[[1]]$name == ""){
      sch[[1]] <- Field$create("V1", eval(parse(text = paste0("int32", "()"))))
    }

    for(i in 1:nrow(schema_fix)){

      col_name <- schema_fix[i, col_name]
      type <- schema_fix[i, type]

      col <- scheme_table[name == col_name | name == tolower(col_name)]
      if(nrow(col) != 1){next}
      index <- col[, index]

      sch[[index]] <- Field$create(sch[[index]]$name, eval(parse(text = paste0(type, "()"))))
    }
  }

  return(sch)

}

#just a wrapper that fix the scheme before opening
open_dataset_fix_sch <- function(paths){

  #basically a wrapper around open_dataset that also does schema fixing

  fileformat <- str_split(paths, "\\.")[[1]][2]

  if(fileformat == "parquet" | is.na(fileformat)){
    head <- open_dataset(paths)
    sch <- head$schema
    sch <- fix_scheme(sch)
    return(open_dataset(paths, schema = sch))
  } else {
    head <- open_dataset(paths, format = fileformat)
    sch <- head$schema
    sch <- fix_scheme(sch)
    joyce <- open_dataset(paths, schema = sch, format = fileformat, skip = ifelse(fileformat == "parquet", 0, 1))
    return(joyce)
  }
}


# Create the arrow dataset ----------------------------------------------------------------------

csv_to_parquet <- function(in_folder, out_folder, overwrite = FALSE, condition_list = NULL,from_year = NULL, to_year = NULL){

  #go through a whole folder and try to turn every file from csv to parquet

  true_files <- NULL
  if(is.null(condition_list)){true_files <- list.files(in_folder)}
  else{
    for(name in condition_list){
      if(name %in% c( "OPDTE","OPDTO" )){
        tempt <- list.files(in_folder)[str_detect(list.files(in_folder),name)]
        tempt <- tempt[str_detect(tempt,"_10")]
      }else{
        tempt <- list.files(in_folder)[str_detect(list.files(in_folder),name)]
      }
      true_files <- c(true_files,tempt)
    }
    if(!is.null(from_year)){
      tlist <- seq(from_year,to_year)
      true_files <- true_files[str_detect(true_files,paste0(tlist,collapse = "|"))]
    }
    message(true_files)
  }

  message("It is recommended to run add_scheme_rule_folder first. Otherwise arrow will fail frequently.")
  for(file in true_files){

    in_path <- paste0(in_folder, "/", file)
    filename <- str_split_1(file, "\\.")[1]

    out_path <- paste0(out_folder, "/", filename, ".parquet")


    fileformat <- str_split_1(file, "\\.")[2]
    if(!fileformat %in% c("csv", "tsv")){warning(filename, ".", fileformat, "is not in a familiar format!")}

    if(file.exists(out_path) & overwrite == FALSE){
      message(paste(filename, "already exists."))
      next
    }

    csv_to_parquet_file(in_path, out_path)

  }
}

csv_to_parquet_file <- function(in_path, out_path){

  #try both arrow reading and (slower) data.table reading

  tryCatch({

    dt <- open_dataset_fix_sch(in_path)
    dt %>% write_parquet(out_path)
    message(paste(out_path, "wrote with arrow."))

  },
  error = function(e) {
    message("Error message: ", e)
    message("Arrow failed, try data.table")

    tryCatch(
      {

        dt <- fread(in_path)
        dt %>% write_parquet(out_path)
        message(paste(out_path, "wrote with data.table"))

      },
      error = function(e) {
        message("Error message: ", e)
        message("All failed!")
      }
    )
  }
  )

}

# Query the parquet dataset ----------------------------------------------

collect_by_ym <- function(query, years = Sys.getenv("START_YEAR"):Sys.getenv("END_YEAR"), only_yearly = FALSE, add = "no", verbose = TRUE){
  dt <- data.table()
  for(y in years){
    for(m in 1:ifelse(only_yearly, 1, 12)){

      assign("y", y, envir = parent.env(environment()))
      assign("m", m, envir = parent.env(environment()))
      new_dt <- eval(enexpr(query), envir = parent.env(environment())) %>% collect() |> as.data.table()

      if(add == "time"){
        new_dt$TIME <- y*12+m
      } else if (add == "ym") {
        new_dt$Y <- y
        new_dt$M <- m
      }

      dt <- dt %>% rbind(new_dt)
      if(verbose){message(y, " ", m, " done")}
    }
  }
  return(dt)
}

#open the relevant arrow datasets with one command!
open_nhi <- function(filename, years = NULL, months = NULL,
                     condition = NULL, columns = NULL,
                     parquet_path = Sys.getenv("ARROW_PATH")){

  #open an nhi file, do two more things theh open_dataset_fix_sch
  #1. find all the file in the provided timeframe and filename
  #2. takes string input for select and filter, which should make programming with it easier

  #if(str_detect(filename, "[a-z]")){stop("Please iuse capitalized file name")}
  if(any(years > 1911)){stop("Please use ROC year.")}
  if(any(months > 12)){stop("Please use valid month.")}

  all_paths <- list.files(path = parquet_path, full.names =TRUE)

  #construct the year selection
  if(is.null(years) & is.null(months)){ym_regex <- "."}
  if(!is.null(years) & is.null(months)){ym_regex <- str_flatten(years, collapse = "|")}
  if(is.null(years) & !is.null(months)){ym_regex <- str_flatten(ifelse(as.numeric(months) < 10, paste0(0,months,"\\D" ), paste0(months,"\\D")), collapse = "|")}
  if(!is.null(years) & !is.null(months)){
    ym_dt <- expand.grid(y = years, m = months) %>% as.data.table()
    ym_dt[, ym := paste0(y,ifelse(as.numeric(m) < 10, paste0(0,m), m))]
    ym_regex <- str_flatten(ym_dt[,ym], collapse = "|")
  }

  paths <- all_paths[str_detect(all_paths, paste0("(?i)", filename))]
  paths <- paths[str_detect(paths, ym_regex)]

  if(length(paths) == 0){warning("Didn't find any file!")}
  #dt <- open_dataset_fix_sch(paths) %>% rename_with(toupper)
  dt <- open_dataset_fix_sch(paths)

  #dt <- dt %>% select(all_of(columns %||% names(dt))) %>%
  #  filter(!!parse_expr(condition %||% "TRUE == TRUE"))

  return(dt)

}

merge_nhi <- function(dt, merged_file, years = NULL, months = NULL, merge_var = NA, pre_filter = TRUE){

  #bascially something that automatically get the matching columns
  #save a little bit of time I guess

  if(is.na(merge_var)){
    if(merged_file %in% c("OPDTO", "IPDTO", "OPDTE")){
      merge_var <- c("FEE_YM", "APPL_TYPE", "HOSP_ID", "APPL_DATE", "CASE_TYPE", "SEQ_NO")
    } else if(merged_file %in% c("ENROL","CATAS","IPDTE")){merge_var <- "ID"}
    else {stop("No merge var with no default (default is provided for DTOs, ENROL.)")}
  }

  to_merge <- open_nhi(merged_file, years = years, months = months)

  #need to filter the relevant ones out first, otherwise crash sometimes
  if(pre_filter & merged_file == "OPDTE"){

    #create the keys
    eo_keys <- dt %>% mutate(eo_key = paste0(SEQ_NO, "_", APPL_DATE, "_", HOSP_ID)) %>%
      distinct(eo_key) %>% collect() %>% unlist()

    #merge with dto
    to_merge <- to_merge %>%  mutate(eo_key = paste0(SEQ_NO, "_", APPL_DATE, "_", HOSP_ID)) %>%
      filter(eo_key %in% eo_keys) #the filtering
  }

  merged <- left_join(dt, to_merge, by = merge_var)
  return(merged)

}

run_til_success <- function(call, max_try = 10){

  #takes a call and run it as a separate file until it returns 0
  #need to include needed package/variables since it will be executed in a new session

  call <- enquo(call)

  call %>% deparse(backtick = TRUE) %>%  str_remove("~") %>% writeLines("code.r")
  return_message <- 1
  try <- 1
  while(return_message != 0 & try < max_try){
    message(try, " try.")
    return_message <- system("Rscript code.r")
    try <- try + 1
  }
  unlink("code.r")
  return(return_message)

}
