# R/00_simulate_raw_site.R
library(dplyr)
library(readr)
library(lubridate)

simulate_site_onboarding_data <- function(seed = 42, n_enc = 1800) {
  dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
  set.seed(seed)
  
  admdad_sim <- tibble(
    genc_id = sprintf("SITE_X_%05d", 1:n_enc),
    hospital_num = sprintf("HOSP_%04d", sample(1:1100, n_enc, replace = TRUE)),
    admission_date_time = as.POSIXct("2025-01-01 00:00:00", tz = "UTC") +
      hours(sample(0:(24 * 364), n_enc, replace = TRUE)),
    length_of_stay_hrs = round(rexp(n_enc, rate = 1/96) + 6, 1)
  ) %>%
    mutate(
      has_ed = runif(n()) < 0.70,
      ed_arrival_date_time = if_else(
        has_ed,
        admission_date_time - minutes(round(runif(n(), 60, 480))),
        as.POSIXct(NA)
      ),
      discharge_date_time = admission_date_time + minutes(round(length_of_stay_hrs * 60)),
      # Check 1 Anomaly: Silent partial feed drop in July 2025
      drop_july = month(admission_date_time) == 7 & runif(n()) < 0.65,
      # Check 4 Anomaly: Discharge earlier than admission (15 rows)
      discharge_date_time = if_else(row_number() <= 15, admission_date_time - hours(6), discharge_date_time),
      # Check 5 Anomaly: Missing hospital_num (18 rows)
      hospital_num = if_else(row_number() %in% 16:33, NA_character_, hospital_num)
    ) %>%
    filter(!drop_july) %>%
    select(genc_id, hospital_num, ed_arrival_date_time, admission_date_time, discharge_date_time) %>%
    # Schema Anomaly: 20 duplicate encounter rows from overlapping ADT feed
    bind_rows(slice(., 101:120))
  
  lab_sim <- admdad_sim %>%
    distinct(genc_id, .keep_all = TRUE) %>%
    slice_sample(n = 5500, replace = TRUE) %>%
    mutate(
      lab_id = row_number(),
      test_name_raw = sample(c("Hemoglobin", "Sodium", "Creatinine", "Troponin I", "WBC"), n(), replace = TRUE),
      result_value = case_when(
        test_name_raw == "Hemoglobin" ~ round(rnorm(n(), 125, 20), 1),
        test_name_raw == "Sodium" ~ round(rnorm(n(), 139, 4), 1),
        test_name_raw == "Creatinine" ~ round(rnorm(n(), 95, 35), 1),
        test_name_raw == "Troponin I" ~ round(rexp(n(), 1/30), 1),
        TRUE ~ round(rnorm(n(), 8.5, 3.2), 1)
      ),
      result_unit = case_when(
        test_name_raw == "Hemoglobin" ~ "g/L",
        test_name_raw == "Sodium" ~ "mmol/L",
        test_name_raw == "Creatinine" ~ "umol/L",
        test_name_raw == "Troponin I" ~ "ng/L",
        TRUE ~ "10^9/L"
      ),
      window_start = coalesce(ed_arrival_date_time, admission_date_time),
      collection_date_time = window_start + minutes(round(runif(n(), 15, 300))),
      # Check 4 Anomaly: ED-phase labs stripped in Q4 (Oct–Dec)
      drop_ed_labs = month(admission_date_time) >= 10 & collection_date_time < admission_date_time,
      # Check 3 Anomaly: Orphan lab records
      genc_id = if_else(row_number() <= 35, paste0("ORPHAN_", row_number()), genc_id),
      # Check 4 Anomaly: Labs timestamped 10 days post-discharge
      collection_date_time = if_else(row_number() %in% 36:70, discharge_date_time + days(10), collection_date_time),
      # Check 5 Anomaly: Missing units
      result_unit = if_else(row_number() %in% 71:115, NA_character_, result_unit),
      # Check 6 Anomaly: Hemoglobin unit shift in Nov–Dec (g/dL instead of g/L)
      result_value = if_else(test_name_raw == "Hemoglobin" & month(collection_date_time) >= 11, round(result_value / 10, 1), result_value),
      result_unit = if_else(test_name_raw == "Hemoglobin" & month(collection_date_time) >= 11 & !is.na(result_unit), "g/dL", result_unit),
      # Check 7 Anomaly: Chemical symbol "Na" exported as literal "NA"
      test_name_raw = if_else(test_name_raw == "Sodium" & row_number() %% 4 == 0, "NA", test_name_raw)
    ) %>%
    filter(!drop_ed_labs) %>%
    select(lab_id, genc_id, test_name_raw, result_value, result_unit, collection_date_time)
  
  write_csv(admdad_sim, "data/raw/site_x_admdad_raw.csv")
  write_csv(lab_sim, "data/raw/site_x_lab_raw.csv")
}
