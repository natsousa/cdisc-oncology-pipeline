# ADTTE - Time to Event Analysis Dataset (OS, PFS, DOR) --------------------------
# Adapted from admiralonco::use_ad_template("ADTTE").
# The predefined tte_source objects (death_event, pd_event, lasta_censor, ...)
# from admiralonco expect ADRS parameters DEATH, PD, LSTA and ADSL LSTALVDT.

derive_adtte <- function(adsl, adrs) {
  subj <- get_admiral_option("subject_keys")
  adsl <- adsl %>%
    filter(ITTFL == "Y") %>%
    derive_vars_merged(
      dataset_add = adrs,
      filter_add = PARAMCD == "RSP" & AVALC == "Y" & ANL01FL == "Y",
      by_vars = subj,
      new_vars = exprs(TEMP_RESPDT = ADT)
    )
  sources <- list(adsl = adsl, adrs = adrs)

  derive_param_tte(
    dataset_adsl = adsl,
    start_date = RANDDT,
    event_conditions = list(death_event),
    censor_conditions = list(lastalive_censor, rand_censor),
    source_datasets = sources,
    set_values_to = exprs(PARAMCD = "OS", PARAM = "Overall Survival")
  ) %>%
    derive_param_tte(
      dataset_adsl = adsl,
      start_date = RANDDT,
      event_conditions = list(pd_event, death_event),
      censor_conditions = list(lasta_censor, rand_censor),
      source_datasets = sources,
      set_values_to = exprs(PARAMCD = "PFS", PARAM = "Progression Free Survival")
    ) %>%
    derive_param_tte(
      dataset_adsl = filter(adsl, !is.na(TEMP_RESPDT)),
      start_date = TEMP_RESPDT,
      event_conditions = list(pd_event, death_event),
      censor_conditions = list(lasta_censor),
      source_datasets = sources,
      set_values_to = exprs(PARAMCD = "DOR", PARAM = "Duration of Response")
    ) %>%
    derive_vars_duration(new_var = AVAL, start_date = STARTDT, end_date = ADT) %>%
    mutate(AVALU = "DAYS") %>%
    derive_var_obs_number(by_vars = subj, order = exprs(PARAMCD), check_type = "error") %>%
    derive_vars_merged(
      dataset_add = adsl,
      new_vars = exprs(TRT01P, TRT01A, AGE, AGEGR1, SEX, ITTFL, SAFFL),
      by_vars = subj
    )
}
