# Step 6 of the analysis request: outputs 6a to 6g by insurer and quintile, in its long format.
# `by` is the column with the quintile (1 = poorest): "quintil" comes from the Step 3 lookup,
# a parquet file with ubigeo and quintil, and needs `quintile_file`
process_endes <- \(endes_file, quintile_file, out_file, by = "quintil") {
  endes <- as.data.table(read_parquet(endes_file))
  if (by == "quintil") {
    endes[as.data.table(read_parquet(quintile_file)), on = "ubigeo", quintil := i.quintil]
  }
  stopifnot("every sampled person needs a quintile from 1 to 5" = endes[[by]] %in% 1:5)

  endes[, provider := fcase(
    qs108 %in% c(10, 14, 40), "MINSA",
    qs108 %in% c(11, 15, 41), "EsSalud",
    qs108 == 20, "private",
    qs107 == 1, "other"
  )]
  # Row of the model, definition, and TRUE or FALSE inside the denominator, NA outside it.
  # "Don't know" (8) stays in the denominator, as in INEI's report. The 2025 questionnaire asks
  # QS100 and QS107 about the last 12 months, not about ever
  outputs <- with(endes, list(
    list("S01", "6a. Diabetes diagnosed by a doctor (QS109)", qs109 == 1),
    list("S02", "6b. Hypertension diagnosed by a doctor, without diabetes (QS102, QS109)",
      qs102 == 1 & qs109 == 2),
    list("S02", "6c. Measured hypertension, mean of two readings >= 140/90 (QS903, QS905)", pa_alta),
    list("S03", "6c. Not previously diagnosed, among measured hypertension (QS102)",
      fifelse(pa_alta, qs102 != 1, NA)),
    list("S04", "6d. Blood pressure measured in the last 12 months (QS100)", qs100 == 1),
    list("S04", "6d. Glucose measured in the last 12 months (QS107)", qs107 == 1),
    list("S04", "6d. Last glucose test at MINSA, among tested (QS108)", provider == "MINSA"),
    list("S04", "6d. Last glucose test at EsSalud, among tested (QS108)", provider == "EsSalud"),
    list("S04", "6d. Last glucose test at a private provider, among tested (QS108)",
      provider == "private"),
    list("S04", "6d. Last glucose test elsewhere or unknown, among tested (QS108)",
      provider == "other"),
    list("T03", "6e. Received or bought diabetes medicines in the last 12 months, among diagnosed (QS111), proxy",
      fifelse(qs109 == 1, qs111 == 1, NA)),
    list("T03", "6e. Received or bought blood pressure medicines in the last 12 months, among diagnosed (QS104), proxy",
      fifelse(qs102 == 1, qs104 == 1, NA)),
    list("T04", "6f. Took diabetes medicines as prescribed, among treated (QS113), proxy",
      fifelse(qs111 == 1, qs113 == 1, NA)),
    list("T04", "6f. Took blood pressure medicines as prescribed, among treated (QS106), proxy",
      fifelse(qs104 == 1, qs106 == 1, NA)),
    list("C02", "6g. Uncontrolled blood pressure (>= 140/90), among diagnosed and treated (QS104), proxy",
      fifelse(qs104 == 1, pa_alta, NA)),
    list("C02", "6g. Mean BMI in kg/m2, adults with a valid weight and height (QS900, QS901), proxy", imc)
  ))

  # The whole sample defines the design. Adults and every group below are domains of it
  old <- options(survey.lonely.psu = "adjust")
  on.exit(options(old))
  design <- survey::svydesign(
    ids = ~hv001, strata = ~hv022, weights = ~peso15_amas,
    data = setDF(endes[, .(hv001, hv022, peso15_amas)])
  )
  adult <- endes$qs23 >= 18
  systems <- with(endes, list(EsSalud = essalud, SIS = sis, Both = essalud | sis)) # Both: either one
  quintiles <- c(list(All = TRUE), map(set_names(1:5, paste0("Q", 1:5)), \(q) endes[[by]] == q))
  subgroups <- with(endes, list(
    All = TRUE, `18-44` = qs23 <= 44, `45-64` = between(qs23, 45, 64), `65+` = qs23 >= 65,
    Men = qssexo == 1, Women = qssexo == 2
  ))

  cells <- CJ(
    output = seq_along(outputs), system = names(systems),
    quintile = names(quintiles), subgroup = names(subgroups), sorted = FALSE
  )
  estimates <- pmap(cells, \(output, system, quintile, subgroup) {
    y <- outputs[[output]][[3]]
    rows <- which(
      adult & systems[[system]] & quintiles[[quintile]] & subgroups[[subgroup]] & !is.na(y)
    )
    n <- length(rows)
    if (n < 10) return(list(n = NA)) # suppressed, as the request asks
    # The variance has one term per cluster with people in the cell, so the t quantile uses those
    # clusters minus one. survey::degf(cell) also subtracts the strata: 0 to 2 df in small cells
    df <- uniqueN(endes$hv001[rows]) - 1
    if (df < 1 || uniqueN(y[rows]) == 1) { # one cluster or all the same: no variance to estimate
      return(list(n = n, estimate = weighted.mean(y[rows], endes$peso15_amas[rows])))
    }
    cell <- update(design, y = y)[rows, ]
    # svyciprop() takes df itself: confint() cannot change it afterwards
    fit <- if (is.logical(y)) {
      survey::svyciprop(~y, cell, method = "xlogit", df = df)
    } else {
      survey::svymean(~y, cell)
    }
    ci <- confint(fit, df = df)
    list(n = n, estimate = coef(fit)[[1]], lo = ci[[1]], hi = ci[[2]])
  })

  definition <- c(quintil = "district poverty quintile", hv270 = "household wealth quintile (HV270)")
  results <- cbind(cells, rbindlist(estimates, fill = TRUE))
  results[, `:=`(
    param_id = map_chr(outputs, 1)[output],
    method = paste0(
      map_chr(outputs, 2)[output], "; 95% CI with the survey design; pregnant women included; ",
      definition[[by]]
    ),
    years = 2025
  )]
  fwrite(results[, .(param_id, system, quintile, subgroup, estimate, lo, hi, n, method, years)], out_file)
  out_file
}
