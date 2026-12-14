# Clinical table/listing/figure outputs ----------------------------------------

count_patients_pct <- function(x, .N_col, ...) {
  n <- length(unique(x[!is.na(x)]))
  rtables::in_rows(
    "n (%)" = sprintf("%d (%.1f%%)", n, 100 * n / .N_col)
  )
}

summarise_age_tlf <- function(x, ...) {
  x <- x[!is.na(x)]
  if (!length(x)) {
    return(rtables::in_rows(
      "n" = 0,
      "Mean (SD)" = "NE",
      "Median" = "NE",
      "Min - Max" = "NE"
    ))
  }
  rtables::in_rows(
    "n" = length(x),
    "Mean (SD)" = sprintf("%.1f (%.1f)", mean(x), stats::sd(x)),
    "Median" = sprintf("%.1f", stats::median(x)),
    "Min - Max" = sprintf("%.1f - %.1f", min(x), max(x))
  )
}

as_tlf_dataframe <- function(table) {
  result <- rtables::as_result_df(
    table,
    data_format = "strings",
    keep_label_rows = TRUE
  )
  metadata_columns <- c(
    "group1", "group1_level", "avar_name", "label_name", "row_num",
    "is_group_summary", "node_class"
  )
  result <- result[, setdiff(names(result), metadata_columns), drop = FALSE]
  names(result)[names(result) == "row_name"] <- "Characteristic"
  result[] <- lapply(result, function(column) {
    column[is.na(column)] <- ""
    column
  })
  result
}

write_tlf_rtf <- function(data, path, title, footnote) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  rtf <- data |>
    r2rtf::rtf_title(
      title = title,
      subtitle = "Illustrative public example data; not for clinical interpretation"
    ) |>
    r2rtf::rtf_body(text_font_size = 9) |>
    r2rtf::rtf_footnote(footnote = footnote, as_table = FALSE) |>
    r2rtf::rtf_encode()
  r2rtf::write_rtf(rtf, path)
  invisible(path)
}

make_rtable_rtf <- function(table, path, title, footnote) {
  write_tlf_rtf(as_tlf_dataframe(table), path, title, footnote)
}

build_clinical_tlfs <- function(adsl, adrs, adtte, sdtm, output_dir) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  treatment_arm <- sort(unique(adsl$TRT01P[!is.na(adsl$TRT01P)]))

  itt <- dplyr::filter(adsl, ITTFL == "Y")
  demo_layout <- rtables::basic_table(title = "Demographics and Baseline Characteristics") |>
    rtables::split_cols_by("TRT01P", show_colcounts = TRUE) |>
    rtables::analyze("AGE", afun = summarise_age_tlf) |>
    rtables::split_rows_by("SEX", label_pos = "topleft") |>
    rtables::analyze("USUBJID", afun = count_patients_pct) |>
    rtables::split_rows_by("AGEGR1", label_pos = "topleft") |>
    rtables::analyze("USUBJID", afun = count_patients_pct)
  demo_table <- rtables::build_table(demo_layout, itt)
  make_rtable_rtf(
    demo_table,
    file.path(output_dir, "t_14_1_demographics.rtf"),
    "Table 14.1.1: Demographics and Baseline Characteristics",
    "Analysis population: randomized subjects (ITT). Percentages use the treatment-arm population as denominator."
  )

  bor_data <- dplyr::filter(adrs, PARAMCD == "BOR", ITTFL == "Y")
  bor_layout <- rtables::basic_table(title = "Best Overall Response") |>
    rtables::split_cols_by("TRT01P", show_colcounts = TRUE) |>
    rtables::split_rows_by("AVALC", label_pos = "topleft") |>
    rtables::analyze("USUBJID", afun = count_patients_pct)
  bor_table <- rtables::build_table(bor_layout, bor_data)
  make_rtable_rtf(
    bor_table,
    file.path(output_dir, "t_14_2_bor.rtf"),
    "Table 14.2.1: Best Overall Response by Treatment Arm",
    "Analysis population: randomized subjects (ITT). BOR categories and derivation follow the illustrative pipeline assumptions."
  )

  response_data <- dplyr::filter(
    adrs,
    PARAMCD %in% c("RSP", "CRSP"),
    ITTFL == "Y"
  ) |>
    dplyr::mutate(
      PARAMCD = factor(
        PARAMCD,
        levels = c("RSP", "CRSP"),
        labels = c("Overall response (RSP)", "Confirmed response (CRSP)")
      )
    )
  response_layout <- rtables::basic_table(title = "Objective Response Rate") |>
    rtables::split_cols_by("TRT01P", show_colcounts = TRUE) |>
    rtables::split_rows_by("PARAMCD", label_pos = "topleft") |>
    tern::count_values(
      vars = "AVALC",
      values = "Y",
      .labels = c(count_fraction = "Responders n (%)"),
      .formats = c(count_fraction = "xx (xx.x%)")
    )
  response_table <- rtables::build_table(response_layout, response_data)
  make_rtable_rtf(
    response_table,
    file.path(output_dir, "t_14_3_response_rate.rtf"),
    "Table 14.2.2: Objective and Confirmed Response Rate",
    "Analysis population: randomized subjects (ITT). The confirmed-response rule is illustrative and must be checked against the study protocol."
  )

  tte <- summarise_tte(adtte)
  tte$PARAMCD <- factor(tte$PARAMCD, levels = c("OS", "PFS", "DOR"))
  tte$TRT01P <- factor(tte$TRT01P, levels = treatment_arm)
  tte$median_days <- ifelse(is.na(tte$median_days), "NE", sprintf("%.1f", tte$median_days))
  tte$lcl_95 <- ifelse(is.na(tte$lcl_95), "NE", sprintf("%.1f", tte$lcl_95))
  tte$ucl_95 <- ifelse(is.na(tte$ucl_95), "NE", sprintf("%.1f", tte$ucl_95))
  tte$N <- as.character(tte$N)
  tte$events <- as.character(tte$events)
  names(tte) <- c(
    "Parameter", "Treatment Arm", "N", "Events", "Median (days)",
    "95% CI Lower", "95% CI Upper"
  )
  write_tlf_rtf(
    tte,
    file.path(output_dir, "t_14_4_time_to_event.rtf"),
    "Table 14.3.1: Time-to-Event Summary",
    "OS, PFS, and DOR are exploratory. Censoring and event definitions must be confirmed against the study protocol and SAP."
  )

  if ("ae" %in% names(sdtm)) {
    ae <- sdtm$ae |>
      dplyr::inner_join(
        dplyr::select(adsl, USUBJID, TRT01P, TRTSDT, SAFFL),
        by = "USUBJID"
      ) |>
      dplyr::mutate(AESTDT = as.Date(substr(AESTDTC, 1, 10))) |>
      dplyr::filter(SAFFL == "Y", !is.na(AESTDT), AESTDT >= TRTSDT) |>
      dplyr::mutate(
        AESOC = dplyr::if_else(is.na(AESOC) | AESOC == "", "Uncoded", AESOC),
        AEDECOD = dplyr::if_else(is.na(AEDECOD) | AEDECOD == "", "Uncoded", AEDECOD)
      )
    if (nrow(ae)) {
      ae_layout <- rtables::basic_table(title = "Treatment-Emergent Adverse Events") |>
        rtables::split_cols_by("TRT01P", show_colcounts = TRUE) |>
        rtables::split_rows_by("AESOC", label_pos = "topleft") |>
        rtables::split_rows_by("AEDECOD", label_pos = "topleft") |>
        rtables::analyze("USUBJID", afun = count_patients_pct)
      ae_table <- rtables::build_table(
        ae_layout,
        ae,
        alt_counts_df = dplyr::filter(adsl, SAFFL == "Y")
      )
      make_rtable_rtf(
        ae_table,
        file.path(output_dir, "t_14_5_teae.rtf"),
        "Table 14.4.1: Treatment-Emergent Adverse Events by System Organ Class and Preferred Term",
        "Safety population. Treatment-emergent events start on or after the first treatment date. Data are from the public CDISC pilot example and are not oncology safety data."
      )
    }
  }

  invisible(list(
    files = list.files(output_dir, pattern = "\\.rtf$", full.names = TRUE),
    response = response_table
  ))
}
