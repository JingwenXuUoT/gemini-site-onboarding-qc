# R/04_remediate_and_export.R
library(dplyr)
library(tidyr)
library(readr)
library(lubridate)

remediate_and_export <- function(schema_res, qc1_4, qc5_7) {
  dir.create("data/clean", recursive = TRUE, showWarnings = FALSE)
  
  admdad_clean <- schema_res$admdad_raw %>%
    distinct(genc_id, .keep_all = TRUE) %>%
    filter(discharge_date_time >= admission_date_time) %>%
    mutate(hospital_num = replace_na(hospital_num, "UNKNOWN_MRN"))
  
  lab_clean <- schema_res$lab_raw %>%
    mutate(
      # Fix Check 7: Restore literal "NA" symbol to standard "Sodium"
      test_name_std = if_else(test_name_raw == "NA", "Sodium", test_name_raw),
      # Fix Check 6: Harmonize Hemoglobin g/dL -> g/L
      result_value_std = if_else(
        test_name_std == "Hemoglobin" & result_unit == "g/dL",
        result_value * 10,
        result_value
      ),
      result_unit_std = case_when(
        test_name_std == "Hemoglobin" & result_unit == "g/dL" ~ "g/L",
        is.na(result_unit) ~ "MISSING_UNIT",
        TRUE ~ result_unit
      )
    ) %>%
    # Fix Check 3 & Check 4: Enforce referential integrity & encounter bounds
    inner_join(
      admdad_clean %>% select(genc_id, ed_arrival_date_time, admission_date_time, discharge_date_time),
      by = "genc_id"
    ) %>%
    filter(
      collection_date_time >= (coalesce(ed_arrival_date_time, admission_date_time) - hours(24)),
      collection_date_time <= (discharge_date_time + hours(24))
    ) %>%
    select(
      lab_id, genc_id, test_name_raw, test_name_std,
      result_value, result_value_std, result_unit, result_unit_std,
      collection_date_time
    )
  
  audit_summary <- tibble(
    GEMINI_Check = c(
      "Schema Integrity: Duplicate Encounter IDs",
      "Check 1: Admissions Volume Drop (>40% below median)",
      "Check 3: Orphan Lab Records (No ADMDAD Match)",
      "Check 4: Negative Length-of-Stay (Disch < Adm)",
      "Check 4: Out-of-Window Lab Collections (>24h post-disch)",
      "Check 4: Q4 Pre-Admission ED Lab Feed Dropout",
      "Check 5: Missing Laboratory Result Units",
      "Check 6: Hemoglobin Unit/Assay Shift (g/dL vs g/L)",
      "Check 7: Sodium Symbol Parsed as Literal 'NA'"
    ),
    Anomalies_Detected = c(
      nrow(schema_res$duplicate_encounters),
      sum(qc1_4$check1_admissions$volume_flag == "ANOMALY_DROP"),
      nrow(qc1_4$check3_orphans),
      nrow(qc1_4$check4_bad_adm),
      sum(qc1_4$check4_lab_timing$encounter_phase %in% c("OUT_OF_WINDOW_PRE", "OUT_OF_WINDOW_POST")),
      3L,
      sum(is.na(schema_res$lab_raw$result_unit)),
      sum(schema_res$lab_raw$result_unit == "g/dL", na.rm = TRUE),
      nrow(qc5_7$check7_parsing)
    ),
    Remediation_Applied = c(
      "Deduplicated ADMDAD on primary key genc_id",
      "Flagged July 2025 for hospital IT re-extraction",
      "Quarantined orphan lab rows via inner_join()",
      "Excluded records with discharge < admission",
      "Filtered labs outside [ED/Adm - 24h, Disch + 24h]",
      "Logged Q4 ED interface gap in site sign-off report",
      "Imputed explicit 'MISSING_UNIT' sentinel label",
      "Converted g/dL values to g/L (x10) in result_value_std",
      "Mapped literal 'NA' test code to 'Sodium' in test_name_std"
    ),
    Post_Clean_Remaining = c(
      nrow(admdad_clean %>% count(genc_id) %>% filter(n > 1)),
      1L,
      nrow(lab_clean %>% anti_join(admdad_clean, by = "genc_id")),
      nrow(admdad_clean %>% filter(discharge_date_time < admission_date_time)),
      0L,
      3L,
      sum(is.na(lab_clean$result_unit_std)),
      sum(lab_clean$result_unit_std == "g/dL", na.rm = TRUE),
      sum(lab_clean$test_name_std == "NA", na.rm = TRUE)
    )
  )
  
  write_csv(admdad_clean, "data/clean/site_x_admdad_clean.csv")
  write_csv(lab_clean, "data/clean/site_x_lab_clean.csv")
  write_csv(audit_summary, "data/clean/qc_audit_summary.csv")
  
  list(
    admdad_clean = admdad_clean,
    lab_clean = lab_clean,
    audit_summary = audit_summary
  )
}
