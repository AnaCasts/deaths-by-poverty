# Step 5 outputs that the FISSAL services file supports: 5a (CAL01), 5d (K04) and the proxy half of
# 5f (C04), by the poverty quintile of the facility district, in the request's long format.
# Adults only. FISSAL gives a single service label (AMBULATORIO), so modality is not identified
process_fissal <- \(services_file, facilities_file, out_file, department_file, year) {
  services <- as.data.table(read_parquet(services_file))[
    format(fecha_atencion, "%Y") == as.character(year),
    .(documento_anonimizado, renaes, sexo, edad, fecha_atencion, monto_bruto)
  ]
  services[, mes := as.integer(format(fecha_atencion, "%m"))]
  facilities <- as.data.table(read_parquet(facilities_file))

  # A patient's facility is the one with the most months, ties going to the latest month
  home <- unique(services[, .(documento_anonimizado, renaes, mes)])[
    , .(meses = .N, ultimo = max(mes)), by = .(documento_anonimizado, renaes)
  ][order(documento_anonimizado, -meses, -ultimo), .SD[1], by = documento_anonimizado]
  patients <- services[order(fecha_atencion), .(
    sexo = names(which.max(table(sexo))),
    edad = edad[.N], # at the latest service
    primer_mes = min(mes), ultimo_mes = max(mes), n_meses = uniqueN(mes), monto = sum(monto_bruto)
  ), by = documento_anonimizado]
  patients[home, on = "documento_anonimizado", renaes := i.renaes]
  patients[facilities, on = "renaes", `:=`(quintil = i.quintil, departamento = i.departamento)]
  patients <- patients[edad >= 18]

  quintiles <- c(list(All = TRUE), map(set_names(1:5, paste0("Q", 1:5)), \(q) patients$quintil %in% q))
  subgroups <- with(patients, list(
    All = TRUE, `18-44` = edad <= 44, `45-64` = between(edad, 45, 64), `65+` = edad >= 65,
    Men = sexo == "M", Women = sexo == "F"
  ))

  # Below 10 patients a cell is suppressed, as the request asks, and nothing is estimated
  fill <- \(n, estimate) {
    if (n < 10) return(list(n = NA_integer_, estimate = NA_real_, lo = NA_real_, hi = NA_real_))
    c(list(n = n), estimate())
  }
  mean_ci <- \(x) {
    ci <- if (uniqueN(x) > 1) t.test(x)$conf.int else c(NA_real_, NA_real_) # constant: no variance
    list(estimate = mean(x), lo = ci[1], hi = ci[2])
  }
  # No record after the last month counts as leaving, except in December, the end of follow-up
  leaving <- \(p) {
    fit <- survival::survfit(survival::Surv(p$ultimo_mes - p$primer_mes, p$ultimo_mes < 12) ~ 1)
    s <- summary(fit, times = 11, extend = TRUE)
    list(estimate = 1 - s$surv, lo = 1 - s$upper, hi = 1 - s$lower)
  }

  note <- paste(
    "facility district: dialysis centres sit in cities, so a weaker proxy for residence than EsSalud",
    "primary care; FISSAL gives a single service label (AMBULATORIO), so modality is not identified,",
    "and about 13 sessions a month is haemodialysis"
  )
  amount <- sprintf(
    "5d. Amount paid (MONTO_BRUTO, soles) per patient-year, adults with services in all 12 months of %d", year
  )
  outputs <- list(
    list("CAL01", sprintf("5a. Adults (18+) with FISSAL services for end-stage CKD in %d", year), \(p) {
      fill(nrow(p), \() list(estimate = nrow(p), lo = NA_real_, hi = NA_real_))
    }),
    list("K04", paste0("mean; ", amount, "; lo and hi: 95% CI (t)"), \(p) {
      fill(sum(p$n_meses == 12), \() mean_ci(p[n_meses == 12, monto]))
    }),
    list("K04", paste0("median; ", amount, "; lo and hi: 25th and 75th percentiles"), \(p) {
      x <- p[n_meses == 12, monto]
      fill(length(x), \() list(estimate = median(x), lo = quantile(x, 0.25)[[1]], hi = quantile(x, 0.75)[[1]]))
    }),
    list("C04", paste(
      "5f, proxy. Kaplan-Meier probability of no further record within 11 months, from the first record",
      "in", year, "(patients already on dialysis are left-truncated); leaving can mean death, transplant",
      "or change of insurer"
    ), \(p) fill(nrow(p), \() leaving(p)))
  )

  cells <- CJ(output = seq_along(outputs), quintile = names(quintiles), subgroup = names(subgroups), sorted = FALSE)
  estimates <- pmap(cells, \(output, quintile, subgroup) {
    outputs[[output]][[3]](patients[quintiles[[quintile]] & subgroups[[subgroup]]])
  })
  results <- cbind(cells, rbindlist(estimates))
  results[, `:=`(
    param_id = map_chr(outputs, 1)[output],
    system = "SIS",
    method = paste0(map_chr(outputs, 2)[output], "; ", note),
    years = year
  )]
  fwrite(results[, .(param_id, system, quintile, subgroup, estimate, lo, hi, n, method, years)], out_file)

  departments <- patients[, .(n = .N), keyby = departamento]
  departments[n < 10, n := NA]
  fwrite(departments, department_file)
  c(out_file, department_file)
}
