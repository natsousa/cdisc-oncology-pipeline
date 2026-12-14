#!/usr/bin/env Rscript
# End-to-end oncology pipeline:
#   SDTM -> sdtmchecks QC -> ADSL / ADRS / ADTTE (admiral, admiralonco) -> summaries

suppressPackageStartupMessages({
  library(admiral)
  library(admiralonco)
  library(dplyr)
})

source("config.R")
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

out <- config$output_dir
adam_dir <- file.path(out, "adam")
tables_dir <- file.path(out, "tables")
dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)

message("1/8 Loading SDTM (", config$sdtm_source, ")")
sdtm <- load_sdtm(config$sdtm_source, config$sdtm_dir)
message("    Domains: ", paste(names(sdtm), collapse = ", "))

message("2/8 Running sdtmchecks")
qc <- run_sdtm_checks(sdtm, out, config$checks_priority, config$checks_type)
print(table(qc$summary$status))
high_fail <- qc$summary[qc$summary$status == "FAIL" & qc$summary$priority == "High", ]
if (nrow(high_fail) > 0) {
  message("    High priority failures: ", paste(high_fail$check, collapse = ", "))
  if (config$stop_on_high_priority) stop("Stopping: High priority SDTM check failures")
}

message("3/8 Deriving ADSL")
adsl <- derive_adsl(sdtm)
write_adam(adsl, "adsl", adam_dir)

message("4/8 Deriving ADRS and ADTTE")
adrs <- derive_adrs(adsl, sdtm, config$response_evaluator)
write_adam(adrs, "adrs", adam_dir)
adtte <- derive_adtte(adsl, adrs)
write_adam(adtte, "adtte", adam_dir)

message("5/8 Producing summaries and figures")
bor <- summarise_bor(adrs)
orr <- summarise_orr(adrs)
tte <- summarise_tte(adtte)
write.csv(bor, file.path(tables_dir, "bor_by_arm.csv"), row.names = FALSE)
write.csv(orr, file.path(tables_dir, "orr_by_arm.csv"), row.names = FALSE)
write.csv(tte, file.path(tables_dir, "tte_medians.csv"), row.names = FALSE)
for (p in c("OS", "PFS")) plot_km(adtte, p, file.path(tables_dir, paste0("km_", tolower(p), ".png")))

message("6/8 Producing RTF tables")
build_clinical_tlfs(adsl, adrs, adtte, sdtm, file.path(out, "tlf"))

message("7/8 Creating define.xml")
write_define_xml("specs/adam_spec.xlsx", file.path(out, "define"))

message("8/8 Rendering HTML report")
render_pipeline_report(out, config$sdtm_source)

print(orr)
print(tte)
message("Done. Outputs in ", normalizePath(out))
