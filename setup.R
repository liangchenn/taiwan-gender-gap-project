#' README
#' ------
#' - author: Liang-Cheng Chen
#' - created_at: 2025-06-19
#' - modified_at:
#'   -
#'
#' What this script does?
#' ======================
#' - This script is used to set up the environment


# Main -------------------------------------------

# 1. set up working directory

ROOT <- "YourRootFolderHere" # e.g. "E:/H112057/"
PROJECT_FOLDER <- "liangcheng/gender-gap"

Sys.setenv(ROOT = ROOT)
Sys.setenv(PROJECT_FOLDER = file.path(ROOT, PROJECT_FOLDER))

# setup the working directory
setwd(PROJECT_FOLDER)


# 2. folder structure creation

folders_to_create <- c(
  # NOTE: please use file.path() to ensure the path structure
  file.path(PROJECT_FOLDER, "data"),
  file.path(PROJECT_FOLDER, "data", "raw"),
  file.path(PROJECT_FOLDER, "data", "output"),
  file.path(PROJECT_FOLDER, "data", "processed"),
  file.path(PROJECT_FOLDER, "data", "external"),
  file.path(PROJECT_FOLDER, "logs"),

  # Ad-hoc for this project
  file.path(PROJECT_FOLDER, "data", "raw", "OPDTE"),
  file.path(PROJECT_FOLDER, "data", "raw", "ENROL")
)

for (folder in folders_to_create) {
  if (!fs::dir_exists(folder)) {
    fs::dir_create(folder)
  }
}


# Post-processing ---------------------------------

# clean up unsed variables
# NOTE: cross-script global variables should be store using Sys.setenv() & Sys.getenv()
rm(list = ls()); gc()
