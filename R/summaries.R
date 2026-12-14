# Summary outputs ---------------------------------------------------------------

summarise_bor <- function(adrs, paramcd = "BOR") {
  adrs %>%
    filter(PARAMCD == paramcd, ITTFL == "Y") %>%
    mutate(AVALC = factor(AVALC, levels = c("CR", "PR", "SD", "NON-CR/NON-PD", "PD", "NE", "MISSING"))) %>%
    count(TRT01P, AVALC, .drop = FALSE) %>%
    group_by(TRT01P) %>%
    mutate(pct = round(100 * n / sum(n), 1)) %>%
    ungroup()
}

summarise_orr <- function(adrs) {
  adrs %>%
    filter(PARAMCD %in% c("RSP", "CRSP"), ITTFL == "Y") %>%
    group_by(PARAMCD, TRT01P) %>%
    summarise(
      N = n(),
      responders = sum(AVALC == "Y"),
      ORR_pct = round(100 * responders / N, 1),
      .groups = "drop"
    )
}

summarise_tte <- function(adtte) {
  fits <- lapply(split(adtte, adtte$PARAMCD), function(d) {
    fit <- survival::survfit(survival::Surv(AVAL, 1 - CNSR) ~ TRT01P, data = d)
    tab <- summary(fit)$table
    if (is.null(dim(tab))) tab <- t(tab)
    data.frame(
      PARAMCD = d$PARAMCD[1],
      TRT01P = sub("^TRT01P=", "", rownames(tab) %||% unique(d$TRT01P)),
      N = tab[, "records"],
      events = tab[, "events"],
      median_days = tab[, "median"],
      lcl_95 = tab[, "0.95LCL"],
      ucl_95 = tab[, "0.95UCL"],
      row.names = NULL
    )
  })
  out <- do.call(rbind, fits)
  rownames(out) <- NULL
  out
}

plot_km <- function(adtte, paramcd, file) {
  d <- adtte[adtte$PARAMCD == paramcd, ]
  fit <- survival::survfit(survival::Surv(AVAL, 1 - CNSR) ~ TRT01P, data = d)
  grDevices::png(file, width = 900, height = 700)
  on.exit(grDevices::dev.off())
  strata_names <- names(fit$strata)
  strata <- sub("^TRT01P=", "", strata_names)
  max_time <- max(d$AVAL, na.rm = TRUE)
  risk_times <- pretty(c(0, max_time), n = 4)
  risk_times <- sort(unique(c(0, risk_times[risk_times > 0 & risk_times <= max_time])))
  risk <- summary(fit, times = risk_times, extend = TRUE)

  graphics::layout(matrix(c(1, 2), nrow = 2), heights = c(3, 1))
  graphics::par(mar = c(0, 5, 4, 2))
  plot(fit,
    col = seq_along(strata), lty = seq_along(strata), mark.time = TRUE,
    xaxt = "n", xlab = "", ylab = "Survival probability",
    main = paste("Kaplan-Meier:", d$PARAM[1])
  )
  graphics::legend("topright", legend = strata, col = seq_along(strata),
    lty = seq_along(strata), bty = "n")
  graphics::axis(1, at = risk_times, labels = FALSE)

  graphics::par(mar = c(4, 5, 0, 2))
  graphics::plot.new()
  graphics::plot.window(xlim = c(0, max_time), ylim = c(0.5, length(strata) + 0.5))
  graphics::axis(1, at = risk_times)
  graphics::axis(2, at = seq_along(strata), labels = strata, las = 1, tick = FALSE)
  graphics::mtext("Number at risk", side = 2, line = 3)
  for (i in seq_along(strata_names)) {
    at_risk <- if (is.null(risk$strata)) {
      risk$n.risk
    } else {
      risk$n.risk[as.character(risk$strata) == strata_names[i]]
    }
    graphics::text(risk_times, i, labels = at_risk)
  }
}
