#' README
#' ======
#'
#' What does this file do?
#' =======================
#' This script build the main
#'
#'
#' What does this file take?
#' =========================
#' - Raw Data: OPDTE[89-109], ENROL[89-109]
#'
#'
#' What does this file output?
#' ===========================
#' - full regression data: `data/processed/full-regression-data.parquet`



# Setup ---------------------------------------------------------------------------------------

source("setup.R")


# Main ----------------------------------------------------------------------------------------

# core info

source("scripts/00-create-physicians-data.R") # daily OPDTE in year file
source("scripts/01-create-physicians-enrollment-data.R") # monthly ENROL
source("scripts/01a-create-main-func-type.R") # main func type monthly
source("scripts/01b-combine-monthly-enrol-to-year.R") # monthly ENROL in year file

source("scripts/02-create-estimation-data.R") # monthly OPDTE + ENROL, saved in year file
source("scripts/02a-create-wday-work-counts.R") # calc. the unqiue wday
source("scripts/02b-create-icd-info.R") # calc. unique ICD code distribution
source("scripts/02c-create-hosp-wday-work-counts.R") # calc. hosp' unique wday


source("scripts/03-combine-annual-estimation-data.R") # combine year file to 1 main est dataset
source("scripts/04-calculate-cumulative-experience.R") # cal. cumulative info, combine with main est data

# additional info

source("scripts/05a-calculate-doctors-patients-info.R") # cal. doc's monthly info (e.g. patient characteristics)
source("scripts/05ab-calculate-patients-info.R") # a patch for doc's monthly pat info

source("scripts/06-hospital-location.R") # hosp location info

source("scripts/07-calculate-avg-patient-info.R")


# combine all info and build final data for regression
source("scripts/xx-create-final-regression-data.R")




# Later ---------------------------------------------------------------------------------------

# source("scripts/pre-cleaning-icd-css.R")
#
# source("scripts/08-residualize-visit-level-data.R")
# source("scripts/09-new-residualization-decomposition.R")



