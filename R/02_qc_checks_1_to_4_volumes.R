# R/02_qc_checks_1_to_4_volume.R
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)

run_qc_checks_1_to_4 <- function(admdad_raw, lab_raw) {
  dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
  
  # Check 1: Admissions Over Time
  check1_admissions <- admdad_raw %>%
    distinct(genc_id, .keep_all = TRUE) %>%
    mutate(adm_month = floor_date(admission_date_time, "month")) %>%
    count(adm_month, name = "admission_count") %>%
    mutate(
      median_vol = median(admission_count),
      pct_of_median = round((admission_count / median_vol) * 100, 1),
      volume_flag = if_else(pct_of_median < 60, "ANOMALY_DROP", "NORMAL")
    )
  
  # Check 2: Data Volume Over Time
  check2_lab_volume <- lab_raw %>%
    mutate(lab_month = floor_date(collection_date_time, "month")) %>%
    count(lab_month, name = "lab_row_count")
  
  # Check 3: Admission-Specific Data Volume & Orphan Linkage
  check3_orphans <- lab_raw %>%
    anti_join(admdad_raw, by = "genc_id")
  
  check3_adm_volume <- admdad_raw %>%
    distinct(genc_id, .keep_all = TRUE) %>%
    mutate(adm_month = floor_date(admission_date_time, "month")) %>%
    left_join(lab_raw %>% count(genc_id, name = "n_labs"), by = "genc_id") %>%
    mutate(n_labs = replace_na(n_labs, 0L)) %>%
    group_by(adm_month) %>%
    summarise(
      encounters = n(),
      mean_labs_per_adm = round(mean(n_labs), 2),
      zero_lab_adm_pct = round(mean(n_labs == 0) * 100, 1),
      .groups = "drop"
    )
  
  # Check 4: Distribution Relative to Admission & Discharge Times
  check4_bad_adm <- admdad_raw %>%
    filter(discharge_date_time < admission_date_time)
  
  check4_lab_timing <- lab_raw %>%
    inner_join(
      admdad_raw %>% distinct(genc_id, ed_arrival_date_time, admission_date_time, discharge_date_time),
      by = "genc_id"
    ) %>%
    mutate(
      adm_month = floor_date(admission_date_time, "month"),
      encounter_phase = case_when(
        collection_date_time < (coalesce(ed_arrival_date_time, admission_date_time) - hours(24)) ~ "OUT_OF_WINDOW_PRE",
        collection_date_time < admission_date_time ~ "ED_STAY_PRE_ADM",
        collection_date_time <= discharge_date_time ~ "INPATIENT_STAY",
        collection_date_time <= (discharge_date_time + hours(24)) ~ "POST_DISCHARGE_24H",
        TRUE ~ "OUT_OF_WINDOW_POST"
      )
    )
  
  # Generate Check 1 & Check 4 Longitudinal Figures
  p_check1 <- ggplot(check1_admissions, aes(x = adm_month, y = admission_count)) +
    geom_line(color = "#1f4e78", linewidth = 1) +
    geom_point(aes(color = volume_flag), size = 3) +
    scale_color_manual(values = c("ANOMALY_DROP" = "#d9534f", "NORMAL" = "#1f4e78")) +
    labs(
      title = "Check 1: Monthly Inpatient Admissions Volume",
      subtitle = "Flags months dropping >40% below site median",
      x = "Admission Month", y = "Admissions", color = "Status"
    ) +
    theme_minimal()
  
  ggsave("outputs/figures/check1_admissions_trend.png", p_check1, width = 8, height = 4, dpi = 150)
  
  p_check4 <- check4_lab_timing %>%
    filter(encounter_phase %in% c("ED_STAY_PRE_ADM", "INPATIENT_STAY")) %>%
    count(adm_month, encounter_phase) %>%
    ggplot(aes(x = adm_month, y = n, fill = encounter_phase)) +
    geom_col(position = "fill") +
    scale_y_continuous(labels = scales::percent_format()) +
    scale_fill_manual(values = c("ED_STAY_PRE_ADM" = "#e67e22", "INPATIENT_STAY" = "#2c3e50")) +
    labs(
      title = "Check 4: Lab Collection Phase Relative to Inpatient Admission",
      subtitle = "Detects missing pre-admission ED labs starting in Q4",
      x = "Admission Month", y = "Share of Labs", fill = "Phase"
    ) +
    theme_minimal()
  
  ggsave("outputs/figures/check4_ed_phase_gap.png", p_check4, width = 8, height = 4, dpi = 150)
  
  list(
    check1_admissions = check1_admissions,
    check2_lab_volume = check2_lab_volume,
    check3_orphans = check3_orphans,
    check3_adm_volume = check3_adm_volume,
    check4_bad_adm = check4_bad_adm,
    check4_lab_timing = check4_lab_timing
  )
}
