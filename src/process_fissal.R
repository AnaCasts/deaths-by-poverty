# Outputs F1, F2, F5 and F7 of the statistician's sheet from FISSAL's private haemodialysis clinics in
# `year`, by quintile of the facility's district (a proxy for the patient's): adults on dialysis, also
# per million SIS adults of the 2025 census (F1); new starts, adults whose first record comes after a
# three-month window without one, times 12/9 (F2); leaving dialysis within a year, a Kaplan-Meier proxy
# observed over 11 months and extended to 12 (F5); and the amount paid per patient-year (F7). FISSAL
# gives a single service label, so modality is not identified: about 13 sessions a month is haemodialysis
process_fissal <- \(patients_file, population_file, out_file, department_file, year) {
  patients <- as.data.table(read_parquet(patients_file))
  population <- as.data.table(read_parquet(population_file))[seguro == "SIS" & edad_min >= 18]
  quintiles <- c("All", paste0("Q", 1:5))
  in_quintile <- \(tab, q, column) if (q == "All") rep(TRUE, nrow(tab)) else tab[[column]] %in% as.integer(sub("Q", "", q))
  subgroups <- list(
    All = \(age, sex) rep(TRUE, length(age)), `18-44` = \(age, sex) age <= 44, `45-64` = \(age, sex) between(age, 45, 64),
    `65+` = \(age, sex) age >= 65, Men = \(age, sex) sex %in% c("M", "Hombre"), Women = \(age, sex) sex %in% c("F", "Mujer")
  )

  mean_ci <- \(x) {
    ci <- if (uniqueN(x) > 1) t.test(x)$conf.int else c(NA_real_, NA_real_) # constant: no variance
    list(estimate = mean(x), lo = ci[1], hi = ci[2])
  }
  # No record after the last month counts as leaving, except in December, the end of follow-up
  leaving <- \(p) {
    if (nrow(p) == 0) return(list(estimate = NA_real_, lo = NA_real_, hi = NA_real_))
    fit <- survival::survfit(survival::Surv(p$ultimo_mes - p$primer_mes, p$ultimo_mes < 12) ~ 1)
    s <- summary(fit, times = 11, extend = TRUE)
    list(estimate = 1 - s$surv^(12 / 11), lo = 1 - s$upper^(12 / 11), hi = 1 - s$lower^(12 / 11))
  }
  cells <- CJ(quintile = quintiles, subgroup = names(subgroups), sorted = FALSE)
  by_cell <- rbindlist(pmap(cells, \(quintile, subgroup) {
    p <- patients[in_quintile(patients, quintile, "quintil") & subgroups[[subgroup]](edad, sexo)]
    adults <- population[in_quintile(population, quintile, "quintil") & subgroups[[subgroup]](edad_min, sexo), sum(personas)]
    starts <- p[primer_mes >= 4, .N]
    rbind(
      data.table(name = "dialysis_patients", estimate = nrow(p), lo = NA_real_, hi = NA_real_, n = nrow(p)),
      data.table(name = "dialysis_per_million", estimate = 1e6 * nrow(p) / adults, lo = NA_real_, hi = NA_real_, n = nrow(p)),
      data.table(name = "dialysis_starts", estimate = starts * 12 / 9, lo = NA_real_, hi = NA_real_, n = starts),
      as.data.table(c(list(name = "mort_dial"), leaving(p), list(n = nrow(p))))
    )[, `:=`(quintile = quintile, subgroup = subgroup)]
  }))
  by_cell[, id := c(dialysis_patients = "F1", dialysis_per_million = "F1", dialysis_starts = "F2", mort_dial = "F5")[name]]
  # F7 by quintile only: adults with services in all 12 months
  costs <- rbindlist(map(quintiles, \(quintile) {
    x <- patients[in_quintile(patients, quintile, "quintil") & n_meses == 12, monto]
    rbind(
      as.data.table(c(list(subgroup = "Private clinics, mean"), if (length(x) > 0) mean_ci(x) else list(estimate = NA_real_, lo = NA_real_, hi = NA_real_), list(n = length(x)))),
      data.table(subgroup = "Private clinics, median", estimate = median(x), lo = quantile(x, 0.25, names = FALSE), hi = quantile(x, 0.75, names = FALSE), n = length(x))
    )[, quintile := quintile]
  }))[, `:=`(id = "F7", name = "c_dial_S")]

  proxy <- "quintile of the facility's district, used as a proxy for the patient's (no dialysis unit is in a Q1 district); FISSAL's private haemodialysis clinics, which it contracts for SIS patients; a single service label, so modality is not identified, and about 13 sessions a month is haemodialysis"
  methods <- c(
    dialysis_patients = sprintf("Adults (18+) with FISSAL dialysis services in %d", year),
    dialysis_per_million = sprintf("Adults with FISSAL dialysis services in %d per million SIS adults of the 2025 census", year),
    dialysis_starts = sprintf("New dialysis starts in %d: adults whose first record is in April or later (no record from January to March), times 12/9", year),
    mort_dial = sprintf("Proxy: Kaplan-Meier probability of no further record within a year, observed over 11 months from the first record in %d and extended to 12 (1 - S(11)^(12/11)); patients already on dialysis are left-truncated; leaving can mean death, transplant or change of insurer, so it is an upper bound of mortality", year),
    c_dial_S = sprintf("Amount paid (MONTO_BRUTO, soles) per patient-year, adults with services in all 12 months of %d; mean with a 95%% t interval, or median with the 25th and 75th percentiles", year)
  )
  out <- rbind(by_cell, costs, use.names = TRUE)[, .(
    id, name, system = "SIS", quintile, subgroup, estimate, lo, hi, n, method = paste0(methods[name], "; ", proxy), years = year
  )]
  fwrite(suppress_small(out), out_file)

  departments <- patients[, .(n = .N), keyby = departamento]
  departments[n < 10, n := NA]
  fwrite(departments, department_file)
  c(out_file, department_file)
}
