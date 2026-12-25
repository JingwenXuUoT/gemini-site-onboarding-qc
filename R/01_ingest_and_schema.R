# R/01_ingest_and_schema.R
library(dplyr)
library(readr)

ingest_and_check_schema <- function() {
  # Enforce explicit column types (prevents NA-heavy timestamp columns from reading as character)
  admdad_raw <- read_csv(
    "data/raw/site_x_admdad_raw.csv",
    na = c("", "NULL"),
    col_types = cols(
      genc_id = col_character(),
      hospital_num = col_character(),
      ed_arrival_date_time = col_datetime(format = ""),
      admission_date_time = col_datetime(format = ""),
      discharge_date_time = col_datetime(format = "")
    )
  )
  
  # Prevent read_csv() from coercing Sodium symbol "Na" into NA
  lab_raw <- read_csv(
    "data/raw/site_x_lab_raw.csv",
    na = c("", "NULL"),
    col_types = cols(
      lab_id = col_integer(),
      genc_id = col_character(),
      test_name_raw = col_character(),
      result_value = col_double(),
      result_unit = col_character(),
      collection_date_time = col_datetime(format = "")
    )
  )
  
  duplicate_encounters <- admdad_raw %>%
    count(genc_id) %>%
    filter(n > 1)
  
  list(
    admdad_raw = admdad_raw,
    lab_raw = lab_raw,
    duplicate_encounters = duplicate_encounters
  )
}
