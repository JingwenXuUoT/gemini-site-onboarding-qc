# R/03_qc_checks_5_to_7_vars.R
library(dplyr)
library(lubridate)

run_qc_checks_5_to_7 <- function(lab_raw) {
  # Check 5: Overall Variable Presence / Missingness Over Time
  check5_presence <- lab_raw %>%
    mutate(lab_month = floor_date(collection_date_time, "month")) %>%
    group_by(lab_month) %>%
    summarise(
      total_rows = n(),
      pct_present_value = round(mean(!is.na(result_value)) * 100, 1),
      pct_present_unit = round(mean(!is.na(result_unit)) * 100, 1),
      .groups = "drop"
    )
  
  # Check 6: Value Distributions & Unit/Assay Shifts
  check6_units <- lab_raw %>%
    filter(test_name_raw %in% c("Hemoglobin", "Sodium", "Creatinine")) %>%
    mutate(lab_month = floor_date(collection_date_time, "month")) %>%
    group_by(test_name_raw, result_unit, lab_month) %>%
    summarise(
      n = n(),
      median_val = round(median(result_value, na.rm = TRUE), 1),
      p05 = round(quantile(result_value, 0.05, na.rm = TRUE), 1),
      p95 = round(quantile(result_value, 0.95, na.rm = TRUE), 1),
      .groups = "drop"
    )
  
  # Check 7: Parsing & Vocabulary Anomalies ("Na" -> "NA")
  check7_parsing <- lab_raw %>%
    filter(test_name_raw == "NA" | is.na(test_name_raw))
  
  list(
    check5_presence = check5_presence,
    check6_units = check6_units,
    check7_parsing = check7_parsing
  )
}
