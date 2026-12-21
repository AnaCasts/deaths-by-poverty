# Outputs D8 and F4 of the statistician's sheet for SIS adults in `anio`, the year of FISSAL's clinic file.
# M: deaths with CKD on any cause line (SINADEF, district of residence). I: new dialysis starts in
# FISSAL's private clinics (first record from April, times 12/9). X: exits from dialysis (last record
# before December, times 12/11). D8, CKD deaths never on dialysis, is M - X floored at 0; it is an
# upper value if some exits were not deaths, and M is its ceiling. F4, the share of kidney failure that
# reaches dialysis, is I / (I + D8), and I / (I + M) its floor. FISSAL's quintile is the facility's
# district, a proxy for the patient's, and no dialysis unit is in a Q1 district, so Q1 is 0 by
# construction. The sensitivity version computes F4 by department (Callao with Lima), where patients
# usually live near their unit, and averages it over the departments where each quintile's deaths occur
kidney_failure_sis <- \(deaths_file, patients_file, out_file, anio = 2022L) {
  year <- anio
  deaths <- as.data.table(read_parquet(deaths_file))[anio == year & seguro == "SIS" & edad >= 18 & erc == TRUE & extranjero == FALSE]
  patients <- as.data.table(read_parquet(patients_file))
  department <- \(dd) fifelse(dd == "07", "15", dd)
  deaths[, dep := department(dd)]
  patients[, dep := department(dd)]

  quintiles <- c("All", paste0("Q", 1:5))
  pick <- \(tab, q) if (q == "All") tab else tab[quintil %in% as.integer(sub("Q", "", q))]
  flows <- rbindlist(map(quintiles, \(q) {
    d <- pick(deaths, q)
    p <- pick(patients, q)
    data.table(quintile = q, M = sum(d$n), starts = p[primer_mes >= 4, .N], I = p[primer_mes >= 4, .N] * 12 / 9, X = p[ultimo_mes < 12, .N] * 12 / 11)
  }))
  flows[, D8 := pmax(0, M - X)]

  per_dep <- merge(
    deaths[!is.na(dep), .(M = sum(n)), by = dep],
    patients[, .(I = sum(primer_mes >= 4) * 12 / 9, X = sum(ultimo_mes < 12) * 12 / 11), by = dep],
    by = "dep", all = TRUE
  )
  per_dep[is.na(M), M := 0][is.na(I), I := 0][is.na(X), X := 0]
  per_dep[, p := fifelse(I + pmax(0, M - X) > 0, I / (I + pmax(0, M - X)), NA_real_)]
  sensitivity <- rbindlist(map(quintiles, \(q) {
    w <- pick(deaths, q)[!is.na(dep), .(w = sum(n)), by = dep][per_dep, on = "dep", nomatch = NULL]
    data.table(quintile = q, estimate = if (nrow(w) > 0) weighted.mean(w$p, w$w, na.rm = TRUE) else NA_real_, n = sum(w$w))
  }))

  tail_note <- "quintile of the facility's district, used as a proxy for the patient's; no dialysis unit is in a Q1 district, so Q1 is 0 by construction"
  common <- sprintf(
    "SIS adults, %d: CKD deaths (SINADEF, N18, N19, E11.2, I12 or I13 on any cause line, district of residence) and FISSAL's private dialysis clinics (starts: first record from April, times 12/9; exits: last record before December, times 12/11); dialysis in public hospitals is not in that year's file", year
  )
  out <- rbind(
    flows[, .(
      id = "D8", name = "ckd_deaths_no_dialysis", quintile, subgroup = "All", estimate = D8, lo = D8, hi = M, n = M,
      method = paste0("Proxy. CKD deaths never on dialysis: CKD deaths minus exits from dialysis, floored at 0; hi assumes no exit is a CKD death; ", common, "; ", tail_note)
    )],
    flows[, .(
      id = "F4", name = "p_krt", quintile, subgroup = "All", estimate = I / (I + D8), lo = I / (I + M), hi = I / (I + D8), n = starts,
      method = paste0("Share of SIS kidney failure that reaches dialysis: starts over starts plus CKD deaths never on dialysis (D8); lo assumes no exit is a CKD death; ", common, "; ", tail_note)
    )],
    sensitivity[, .(
      id = "F4", name = "p_krt", quintile, subgroup = "By department", estimate, lo = NA_real_, hi = NA_real_, n,
      method = paste0("Sensitivity: p_krt computed by department (Callao with Lima) and averaged over the departments where the quintile's CKD deaths occur, weighted by those deaths; ", common, "; ", tail_note)
    )]
  )[, .(id, name, system = "SIS", quintile, subgroup, estimate, lo, hi, n, method, years = year)]
  fwrite(suppress_small(out), out_file)
  out_file
}
