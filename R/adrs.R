# ADRS - Response Analysis Dataset, RECIST 1.1 (admiral + admiralonco) ----------
# Adapted from admiralonco::use_ad_template("ADRS").

worst_resp <- function(arg) {
  dplyr::case_when(
    arg == "NE" ~ 1,
    arg == "CR" ~ 2,
    arg == "PR" ~ 3,
    arg == "SD" ~ 4,
    arg == "NON-CR/NON-PD" ~ 5,
    arg == "PD" ~ 6,
    TRUE ~ 0
  )
}

derive_adrs <- function(adsl, sdtm, evaluator = "INVESTIGATOR") {
  rs <- sdtm$rs
  tu <- sdtm$tu
  subj <- get_admiral_option("subject_keys")
  adsl_vars <- exprs(RANDDT)
  assessor <- if (evaluator == "INVESTIGATOR") "Investigator" else "Independent Review"

  # Common PARAM metadata for response parameters
  resp_param <- function(paramcd, param, aval = NULL) {
    vals <- exprs(
      PARAMCD = !!paramcd,
      PARAM = !!paste(param, "by", assessor),
      PARCAT1 = "Tumor Response",
      PARCAT2 = !!assessor,
      PARCAT3 = "RECIST 1.1",
      ANL01FL = "Y"
    )
    if (!is.null(aval)) vals$AVAL <- aval
    vals
  }
  yn <- expr(yn_to_numeric(AVALC))
  resp <- expr(aval_resp(AVALC))

  adrs <- rs %>%
    filter(USUBJID %in% adsl$USUBJID, RSEVAL == evaluator, RSTESTCD == "OVRLRESP") %>%
    derive_vars_merged(dataset_add = adsl, new_vars = adsl_vars, by_vars = subj) %>%
    mutate(
      PARAMCD = "OVR",
      PARAM = paste("Overall Response by", assessor),
      PARCAT1 = "Tumor Response",
      PARCAT2 = assessor,
      PARCAT3 = "RECIST 1.1"
    ) %>%
    derive_vars_dt(dtc = RSDTC, new_vars_prefix = "A", highest_imputation = "D", date_imputation = "last") %>%
    mutate(AVISIT = VISIT, AVALC = RSSTRESC, AVAL = aval_resp(AVALC)) %>%
    # ANL01FL: worst valid response per date on/after randomization
    restrict_derivation(
      derivation = derive_var_extreme_flag,
      args = params(
        by_vars = c(subj, exprs(ADT)),
        order = exprs(worst_resp(AVALC), RSSEQ),
        new_var = ANL01FL,
        mode = "last"
      ),
      filter = !is.na(AVAL) & ADT >= RANDDT
    ) %>%
    # ANL02FL: assessments up to and including first PD
    derive_var_relative_flag(
      by_vars = subj,
      order = exprs(ADT, RSSEQ),
      new_var = ANL02FL,
      condition = AVALC == "PD",
      mode = "first",
      selection = "before",
      inclusive = TRUE
    )

  ovr <- filter(adrs, PARAMCD == "OVR" & ANL01FL == "Y" & ANL02FL == "Y")
  sources <- list(ovr = ovr, adsl = adsl)

  no_data_n <- event(
    dataset_name = "adsl", condition = TRUE,
    set_values_to = exprs(AVALC = "N"), keep_source_vars = adsl_vars
  )
  no_data_missing <- event(
    dataset_name = "adsl", condition = TRUE,
    set_values_to = exprs(AVALC = "MISSING"), keep_source_vars = adsl_vars
  )

  adrs <- adrs %>%
    derive_extreme_records(
      dataset_ref = adsl,
      dataset_add = adrs,
      by_vars = subj,
      filter_add = PARAMCD == "OVR" & AVALC == "PD" & ANL01FL == "Y",
      order = exprs(ADT, RSSEQ),
      mode = "first",
      exist_flag = AVALC,
      false_value = "N",
      set_values_to = resp_param("PD", "Disease Progression", yn)
    ) %>%
    derive_extreme_event(
      by_vars = subj,
      order = exprs(event_nr, ADT),
      tmp_event_nr_var = event_nr,
      mode = "first",
      events = list(rsp_y, no_data_n),
      source_datasets = sources,
      set_values_to = resp_param("RSP", "Response (confirmation not required)", yn)
    ) %>%
    derive_extreme_event(
      by_vars = subj,
      order = exprs(event_nr, ADT),
      tmp_event_nr_var = event_nr,
      mode = "first",
      events = list(bor_cr, bor_pr, bor_sd, bor_non_crpd, bor_pd, bor_ne, no_data_missing),
      source_datasets = sources,
      set_values_to = resp_param("BOR", "Best Overall Response", resp)
    ) %>%
    derive_extreme_event(
      by_vars = subj,
      order = exprs(desc(AVALC), ADT, event_nr),
      tmp_event_nr_var = event_nr,
      mode = "first",
      events = list(crsp_y_cr, crsp_y_pr, no_data_n),
      source_datasets = sources,
      set_values_to = resp_param("CRSP", "Confirmed Response", yn)
    ) %>%
    derive_extreme_event(
      by_vars = subj,
      order = exprs(event_nr, ADT),
      tmp_event_nr_var = event_nr,
      mode = "first",
      events = list(cbor_cr, cbor_pr, bor_sd, bor_non_crpd, bor_pd, bor_ne, no_data_missing),
      source_datasets = sources,
      set_values_to = resp_param("CBOR", "Best Confirmed Overall Response", resp)
    ) %>%
    derive_extreme_records(
      dataset_ref = adsl,
      dataset_add = adrs,
      by_vars = subj,
      filter_add = PARAMCD == "OVR" & ANL01FL == "Y",
      order = exprs(ADT, RSSEQ),
      mode = "last",
      set_values_to = resp_param("LSTA", "Last Disease Assessment")
    )

  # Death as a reference event for PFS
  adsldth <- select(adsl, !!!subj, DTHDT, !!!adsl_vars)
  adrs <- adrs %>%
    derive_extreme_records(
      dataset_ref = adsldth,
      dataset_add = adsldth,
      by_vars = subj,
      filter_add = !is.na(DTHDT),
      exist_flag = AVALC,
      false_value = "N",
      set_values_to = exprs(
        PARAMCD = "DEATH", PARAM = "Death", PARCAT1 = "Reference Event",
        ANL01FL = "Y", AVAL = yn_to_numeric(AVALC), ADT = DTHDT
      )
    ) %>%
    select(-DTHDT)

  # Measurable (target) disease at screening
  adrs <- adrs %>%
    derive_param_exist_flag(
      dataset_ref = select(adsl, !!!subj, !!!adsl_vars),
      dataset_add = tu,
      condition = TUEVAL == !!evaluator & TUSTRESC == "TARGET" & VISIT == "SCREENING",
      false_value = "N",
      missing_value = "N",
      set_values_to = exprs(
        PARAMCD = "MDIS",
        PARAM = !!paste("Measurable Disease at Baseline by", assessor),
        PARCAT2 = !!assessor,
        PARCAT3 = "RECIST 1.1",
        AVAL = yn_to_numeric(AVALC),
        ANL01FL = "Y"
      )
    )

  adrs %>%
    derive_var_obs_number(
      by_vars = subj,
      order = exprs(PARAMCD, ADT, VISITNUM, RSSEQ),
      check_type = "error"
    ) %>%
    derive_vars_merged(
      dataset_add = select(adsl, !!!subj, TRT01P, TRT01A, AGE, SEX, ITTFL, SAFFL),
      by_vars = subj
    )
}
