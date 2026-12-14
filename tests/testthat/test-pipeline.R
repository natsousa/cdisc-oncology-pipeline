suppressPackageStartupMessages({
  library(admiral)
  library(admiralonco)
  library(dplyr)
})
root <- testthat::test_path("..", "..")
for (f in list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE)) source(f)

sdtm <- load_sdtm("pharmaversesdtm")
adsl <- derive_adsl(sdtm)
adrs <- derive_adrs(adsl, sdtm)
adtte <- derive_adtte(adsl, adrs)

test_that("load_sdtm reads domains from files and fails on missing required ones", {
  dir <- withr::local_tempdir()
  for (d in c("dm", "ds", "ex")) haven::write_xpt(sdtm[[d]], file.path(dir, paste0(d, ".xpt")))
  write.csv(sdtm$rs, file.path(dir, "rs.csv"), row.names = FALSE)
  expect_error(load_sdtm("files", dir), "tu")

  write.csv(sdtm$tu, file.path(dir, "tu.csv"), row.names = FALSE)
  loaded <- load_sdtm("files", dir)
  expect_setequal(names(loaded), c("dm", "ds", "ex", "rs", "tu"))
  expect_equal(nrow(loaded$rs), nrow(sdtm$rs))
})

test_that("run_sdtm_checks summarises results and leaves the global env untouched", {
  assign("dm", "sentinel", envir = globalenv())
  on.exit(rm("dm", envir = globalenv()))
  out <- withr::local_tempdir()

  qc <- run_sdtm_checks(sdtm, out, priority = "High", type = "ONC")

  expect_identical(get("dm", envir = globalenv()), "sentinel")
  expect_false(exists("rs", envir = globalenv(), inherits = FALSE))
  expect_true(all(qc$summary$status %in% c("PASS", "FAIL", "NOT RUN")))
  expect_true("check_tr_trstresn_ldiam" %in% qc$summary$check[qc$summary$status == "FAIL"])
  expect_true(file.exists(file.path(out, "sdtm_checks_report.xlsx")))
})

test_that("ADSL has one record per non-screen-failure subject", {
  expect_equal(anyDuplicated(adsl$USUBJID), 0)
  expect_false(any(adsl$ARMCD == "Scrnfail"))
  expect_true(all(adsl$ITTFL %in% c("Y", "N")))
})

test_that("ADRS has one BOR/CBOR per subject with valid RECIST categories", {
  for (p in c("BOR", "CBOR")) {
    d <- filter(adrs, PARAMCD == p)
    expect_equal(nrow(d), nrow(adsl))
    expect_true(all(d$AVALC %in% c("CR", "PR", "SD", "NON-CR/NON-PD", "PD", "NE", "MISSING")))
  }
  expect_equal(anyDuplicated(adrs[c("USUBJID", "ASEQ")]), 0)
  expect_match(unique(filter(adrs, PARAMCD == "BOR")$PARAM), "by Investigator$")
})

test_that("ADRS honours the independent assessor option", {
  irf <- derive_adrs(adsl, sdtm, evaluator = "INDEPENDENT ASSESSOR")
  expect_match(unique(filter(irf, PARAMCD == "BOR")$PARAM), "by Independent Review$")
  expect_true(all(filter(irf, PARAMCD == "OVR")$RSEVAL == "INDEPENDENT ASSESSOR"))
})

test_that("ADTTE derives OS/PFS for ITT and DOR only for responders", {
  n_itt <- sum(adsl$ITTFL == "Y")
  expect_equal(sum(adtte$PARAMCD == "OS"), n_itt)
  expect_equal(sum(adtte$PARAMCD == "PFS"), n_itt)
  n_resp <- sum(adrs$PARAMCD == "RSP" & adrs$AVALC == "Y")
  expect_equal(sum(adtte$PARAMCD == "DOR"), n_resp)
  expect_true(all(adtte$CNSR %in% c(0, 1)))
  expect_true(all(adtte$AVAL >= 1))
})

test_that("ADaM specification applies XPT dataset and variable labels", {
  spec_path <- file.path(root, "specs", "adam_spec.xlsx")
  spec <- read_adam_spec(spec_path)
  expect_setequal(spec$datasets$dataset, c("ADSL", "ADRS", "ADTTE"))

  out <- withr::local_tempdir()
  write_adam(adsl, "adsl", out, spec_path)
  exported <- haven::read_xpt(file.path(out, "adsl.xpt"))
  expect_identical(attr(exported, "label"), "Subject Level Analysis Dataset")
  expect_identical(attr(exported$USUBJID, "label"), "Unique Subject Identifier")
  expect_identical(names(exported), names(adsl))
})

test_that("define.xml is generated with HTML and check report", {
  out <- withr::local_tempdir()
  xml <- write_define_xml(file.path(root, "specs", "adam_spec.xlsx"), out)
  expect_true(file.exists(xml))
  expect_true(file.exists(file.path(out, "define.adam.html")))
  expect_true(file.exists(file.path(out, "check.adam.html")))
  expect_s3_class(xml2::read_xml(xml), "xml_document")
})

test_that("clinical TLFs are written as RTF files", {
  out <- withr::local_tempdir()
  result <- build_clinical_tlfs(adsl, adrs, adtte, sdtm, out)
  expect_true(all(file.exists(result$files)))
  expect_true(any(grepl("t_14_1_demographics.rtf$", result$files)))
  expect_true(any(grepl("t_14_3_response_rate.rtf$", result$files)))
  expect_true(any(grepl("t_14_5_teae.rtf$", result$files)))
  expect_match(readLines(result$files[[1]], n = 1), "\\\\rtf")
})
