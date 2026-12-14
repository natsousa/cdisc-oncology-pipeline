# SDTM conformance checks with {sdtmchecks} -------------------------------------

summarise_checks <- function(res) {
  meta <- sdtmchecks::sdtmchecksmeta[, c("check", "category", "priority", "domains")]
  out <- data.frame(
    check = names(res),
    title = vapply(res, function(x) x$xls_title, character(1)),
    n_records = vapply(res, function(x) as.integer(x$nrec), integer(1)),
    message = vapply(res, function(x) paste(x$msg, collapse = " "), character(1)),
    notes = vapply(res, function(x) paste(x$notes, collapse = " "), character(1)),
    row.names = NULL
  )
  out$status <- ifelse(grepl("not run", out$notes, ignore.case = TRUE), "NOT RUN",
    ifelse(out$n_records > 0, "FAIL", "PASS")
  )
  out <- merge(out, meta, by = "check", all.x = TRUE)
  out[order(match(out$status, c("FAIL", "NOT RUN", "PASS")), out$priority, out$check), ]
}

run_sdtm_checks <- function(sdtm,
                            output_dir = "output",
                            priority = c("High", "Medium", "Low"),
                            type = c("ALL", "ONC")) {
  # run_all_checks() needs the package attached and finds domains by their
  # lowercase name in .GlobalEnv; stage them there and restore afterwards.
  suppressPackageStartupMessages(library(sdtmchecks))
  genv <- globalenv()
  clashes <- intersect(names(sdtm), ls(genv))
  backup <- mget(clashes, envir = genv)
  on.exit({
    rm(list = names(sdtm), envir = genv)
    list2env(backup, envir = genv)
  }, add = TRUE)
  list2env(sdtm, envir = genv)

  res <- sdtmchecks::run_all_checks(
    metads = sdtmchecks::sdtmchecksmeta,
    priority = priority,
    type = type,
    verbose = FALSE
  )

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  sdtmchecks::report_to_xlsx(res, outfile = file.path(output_dir, "sdtm_checks_report.xlsx"))
  summary <- summarise_checks(res)
  utils::write.csv(summary, file.path(output_dir, "sdtm_checks_summary.csv"), row.names = FALSE)

  list(results = res, summary = summary)
}
