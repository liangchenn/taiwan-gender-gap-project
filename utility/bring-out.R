get_bringout_form <- function(folder, bring_script_out = FALSE){
  #get each type of files
  fs <- list.files(folder)
  
  scripts <- fs[str_ends(fs, "\\.R")]
  images <- fs[str_ends(fs, "\\.png|\\.PNG|\\.jpg|\\.JPG")]
  others <- fs[str_ends(fs, "\\.txt|\\.csv")]
  
  #get file sizes
  scriptsize <- sum(file.size(paste0(folder, scripts)))/1024
  imagessize <- sum(file.size(paste0(folder, images)))/1024 * (length(images) > 0)
  otherssize <- sum(file.size(paste0(folder, others)))/1024 * (length(others) > 0)
  
  #size report
  lines <- list()
  lines[[1]] <- paste0("程式：共攜出 ", ifelse(bring_script_out, length(scripts), " "), " 件；", 
                       ifelse(bring_script_out, round(scriptsize, 1), " "), " KB")
  lines[[2]] <- "圖檔(含統計結果數值)：共攜出  張；  KB"
  lines[[3]] <- paste0("圖檔(不含統計結果數值)：共攜出 ", length(images)," 張； ",round(imagessize, 1) , " KB")
  lines[[4]] <- paste0("統計結果檔：共攜出 ", length(others)," 件； ",round(otherssize, 1) , " KB")
  lines[[5]] <- "其他檔案：共攜出    件；   KB"
  lines[[6]] <- paste0("總容量： ", round(imagessize+otherssize+scriptsize*bring_script_out, 1), " KB")
  
  #description template
  get_desc <- function(filename){
    page  <- ifelse(str_ends(filename, ".csv"), "，頁1", "")
    return(paste0("檔案名稱：", filename, page, "\n內容：\n"))
  }
  
  sizereport <- paste0(str_flatten(lines, collapse = "\n"), "\n")
  scriptpart <- paste0(str_flatten(paste0("程式檔名", 1:length(scripts), "：", scripts), collapse = "\n"), "\n")
  description <- paste0(str_flatten(get_desc(fs[!str_ends(fs, "\\.R")]), collapse = "\n"), "\n")
  cat(scriptpart)
  cat(sizereport)
  cat(description)
}



get_bringout_form("E:/H111235/傳輸資料_H111235/20240530_H111235_陳亮丞2/", bring_script_out = T)
