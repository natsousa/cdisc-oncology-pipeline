# ADSL - Subject Level Analysis Dataset (admiral) --------------------------------
# Adapted from admiral::use_ad_template("ADSL") with oncology population flags.

format_agegr1 <- function(x) {
  dplyr::case_when(
    x < 65 ~ "<65",
    x >= 65 ~ ">=65",
    TRUE ~ "Missing"
  )
}

format_eosstt <- function(x) {
  dplyr::case_when(
    x %in% "COMPLETED" ~ "COMPLETED",
    x %in% "SCREEN FAILURE" ~ NA_character_,
    !is.na(x) ~ "DISCONTINUED",
    TRUE ~ "ONGOING"
  )
}

is_dosed <- function(EXDOSE, EXTRT) {
  EXDOSE > 0 | (EXDOSE == 0 & grepl("PLACEBO", EXTRT))
}

derive_adsl <- function(sdtm) {
  dm <- sdtm$dm
  ds <- sdtm$ds
  ex <- sdtm$ex
  ae <- sdtm$ae
  lb <- sdtm$lb

  ex_ext <- ex %>%
    derive_vars_dtm(dtc = EXSTDTC, new_vars_prefix = "EXST") %>%
    derive_vars_dtm(dtc = EXENDTC, new_vars_prefix = "EXEN", time_imputation = "last")

  ds_ext <- derive_vars_dt(ds, dtc = DSSTDTC, new_vars_prefix = "DSST")

  adsl <- dm %>%
    filter(ARMCD != "Scrnfail") %>%
    mutate(TRT01P = ARM, TRT01A = ACTARM) %>%
    derive_vars_merged(
      dataset_add = ex_ext,
      filter_add = is_dosed(EXDOSE, EXTRT) & !is.na(EXSTDTM),
      new_vars = exprs(TRTSDTM = EXSTDTM, TRTSTMF = EXSTTMF),
      order = exprs(EXSTDTM, EXSEQ),
      mode = "first",
      by_vars = exprs(STUDYID, USUBJID)
    ) %>%
    derive_vars_merged(
      dataset_add = ex_ext,
      filter_add = is_dosed(EXDOSE, EXTRT) & !is.na(EXENDTM),
      new_vars = exprs(TRTEDTM = EXENDTM, TRTETMF = EXENTMF),
      order = exprs(EXENDTM, EXSEQ),
      mode = "last",
      by_vars = exprs(STUDYID, USUBJID)
    ) %>%
    derive_vars_dtm_to_dt(source_vars = exprs(TRTSDTM, TRTEDTM)) %>%
    derive_var_trtdurd() %>%
    derive_vars_merged(
      dataset_add = ds_ext,
      filter_add = DSDECOD == "RANDOMIZED",
      by_vars = exprs(STUDYID, USUBJID),
      new_vars = exprs(RANDDT = DSSTDT)
    ) %>%
    derive_vars_merged(
      dataset_add = ds_ext,
      filter_add = DSCAT == "DISPOSITION EVENT" & DSDECOD != "SCREEN FAILURE",
      by_vars = exprs(STUDYID, USUBJID),
      new_vars = exprs(EOSDT = DSSTDT)
    ) %>%
    derive_vars_merged(
      dataset_add = ds_ext,
      filter_add = DSCAT == "DISPOSITION EVENT",
      by_vars = exprs(STUDYID, USUBJID),
      new_vars = exprs(EOSSTT = format_eosstt(DSDECOD)),
      missing_values = exprs(EOSSTT = "ONGOING")
    ) %>%
    derive_vars_dt(
      new_vars_prefix = "DTH",
      dtc = DTHDTC,
      highest_imputation = "M",
      date_imputation = "first"
    )

  # Last known alive date from AE, LB and treatment end
  lstalv_events <- list(
    event(
      dataset_name = "ae",
      order = exprs(AESTDTC, AESEQ),
      condition = !is.na(AESTDTC),
      set_values_to = exprs(LSTALVDT = convert_dtc_to_dt(AESTDTC, highest_imputation = "M"), seq = AESEQ)
    ),
    event(
      dataset_name = "ae",
      order = exprs(AEENDTC, AESEQ),
      condition = !is.na(AEENDTC),
      set_values_to = exprs(LSTALVDT = convert_dtc_to_dt(AEENDTC, highest_imputation = "M"), seq = AESEQ)
    ),
    event(
      dataset_name = "lb",
      order = exprs(LBDTC, LBSEQ),
      condition = !is.na(LBDTC),
      set_values_to = exprs(LSTALVDT = convert_dtc_to_dt(LBDTC, highest_imputation = "M"), seq = LBSEQ)
    ),
    event(
      dataset_name = "adsl",
      condition = !is.na(TRTEDT),
      set_values_to = exprs(LSTALVDT = TRTEDT, seq = NA_integer_)
    )
  )

  adsl %>%
    derive_vars_extreme_event(
      by_vars = exprs(STUDYID, USUBJID),
      events = lstalv_events,
      source_datasets = list(ae = ae, lb = lb, adsl = adsl),
      tmp_event_nr_var = event_nr,
      order = exprs(LSTALVDT, seq, event_nr),
      mode = "last",
      new_vars = exprs(LSTALVDT)
    ) %>%
    derive_var_merged_exist_flag(
      dataset_add = ex,
      by_vars = exprs(STUDYID, USUBJID),
      new_var = SAFFL,
      condition = is_dosed(EXDOSE, EXTRT),
      false_value = "N",
      missing_value = "N"
    ) %>%
    mutate(
      ITTFL = if_else(!is.na(RANDDT), "Y", "N"),
      AGEGR1 = format_agegr1(AGE),
      DOMAIN = NULL
    )
}
