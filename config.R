# Pipeline configuration ------------------------------------------------------
# Override any value with environment variables, e.g.
#   SDTM_SOURCE=files SDTM_DIR=/path/to/sdtm Rscript run_pipeline.R

config <- list(
  # "pharmaversesdtm" = built-in CDISC pilot oncology example data
  # "files"           = read <domain>.xpt / .sas7bdat / .csv from sdtm_dir
  sdtm_source = Sys.getenv("SDTM_SOURCE", "pharmaversesdtm"),
  sdtm_dir = Sys.getenv("SDTM_DIR", "data/sdtm"),
  output_dir = Sys.getenv("OUTPUT_DIR", "output"),

  # sdtmchecks selection (see sdtmchecks::sdtmchecksmeta)
  checks_priority = c("High", "Medium", "Low"),
  checks_type = c("ALL", "ONC"),
  # Stop before ADaM derivation if any High priority check fails
  stop_on_high_priority = as.logical(Sys.getenv("STOP_ON_HIGH_PRIORITY", "FALSE")),

  # Response assessor used for ADRS/ADTTE: "INVESTIGATOR" or "INDEPENDENT ASSESSOR"
  response_evaluator = Sys.getenv("RESPONSE_EVALUATOR", "INVESTIGATOR")
)
