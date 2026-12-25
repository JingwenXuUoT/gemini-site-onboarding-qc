# R/run_all.R
source("R/00_simulate_raw_site.R")
source("R/01_ingest_and_schema.R")
source("R/02_qc_checks_1_to_4_volumes.R")
source("R/03_qc_checks_5_to_7_vars.R")
source("R/04_remediate_and_export.R")

simulate_site_onboarding_data()
schema_res <- ingest_and_check_schema()
qc1_4 <- run_qc_checks_1_to_4(schema_res$admdad_raw, schema_res$lab_raw)
qc5_7 <- run_qc_checks_5_to_7(schema_res$lab_raw)
final_res <- remediate_and_export(schema_res, qc1_4, qc5_7)

print(final_res$audit_summary)

