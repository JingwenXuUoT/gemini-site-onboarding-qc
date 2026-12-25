# Clinical Site Onboarding Data Quality Pipeline (GEMINI QC1–QC7 Framework)

An end-to-end, reproducible R data quality and harmonization pipeline modeled on **GEMINI's 7 Computational Data Validation Checks** (`PMC7936532` / `PMID 40079834`). This project simulates onboarding a new hospital site (`ADMDAD` admissions and `LAB` biochemistry/hematology feeds) into a standardized Data Reference Model (DRM), detects structural and clinical anomalies, applies programmatic remediation, and generates an automated R Markdown audit report.

## [Result](https://jingwenxuuot.github.io/gemini-site-onboarding-qc/reports/dp_audit_report.html)

## Repository Structure
* `R/00_simulate_raw_site.R` — Simulates multi-table hospital extracts (`ADMDAD` & `LAB`) with realistic site-onboarding anomalies.
* `R/01_ingest_and_schema.R` — Enforces explicit column types (`readr`) to prevent parser coercion bugs and checks primary key (`genc_id`) uniqueness.
* `R/02_qc_checks_1_to_4_volume.R` — Implements longitudinal volume tracking (`Checks 1–3`), orphan record detection (`anti_join`), and Emergency Department-to-inpatient timestamp boundary checks (`Check 4`).
* `R/03_qc_checks_5_to_7_vars.R` — Audits variable-level missingness (`Check 5`), detects assay/unit shifts (`g/dL` vs. `g/L`, `Check 6`), and catches literal `"NA"` parsing errors for Sodium (`"Na"`, `Check 7`).
* `R/04_remediate_and_export.R` — Harmonizes units and vocabularies, quarantines unlinked/implausible records, and outputs validated CSVs + an audit summary table.
* `reports/dp_audit_report.Rmd` — Reproducible R Markdown audit report (`dp_audit_report.html`).

## Key Anomalies Detected & Remediated
1. **Primary Key & Referential Integrity:** Deduplicated overlapping ADT encounter rows (`genc_id`) and quarantined orphan laboratory records via `anti_join()`/`inner_join()`.
2. **Longitudinal & Phase Dropouts:** Flagged a >40% admissions drop in July (`Check 1`) and missing pre-admission Emergency Department labs in Q4 (`Check 4`) for hospital IT re-extraction.
3. **Unit Drift & Parser Coercion:** Converted November–December Hemoglobin values from `g/dL` to `g/L` (`Check 6`) and restored chemical symbol `"Na"` records coerced to `"NA"` back to `"Sodium"` (`Check 7`).

## How to Reproduce
1. Open `gemini-site-onboarding-qc.Rproj` in RStudio.
2. Run `source("R/run_all.R")` to execute the full QC pipeline and regenerate clean datasets and `ggplot2` diagnostic figures.
3. Knit `reports/dp_audit_report.Rmd` to produce the HTML audit report.
