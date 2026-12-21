# Outputs F1, F3, F7 and F8 of the statistician's sheet from FISSAL's 2025 file of public hospitals, by
# quintile of the facility's district (a proxy for the patient's). The file has no procedure code, but
# a haemodialysis session costs `tarifa_sesion` and larger amounts are exact multiples of it, which
# clean_fissal_services() turned into sessions. F1: adults with sessions in three months or more. F3:
# no file identifies peritoneal dialysis, so FISSAL's published 2025 totals give the national share
# (`oficial`, from FISSAL's note of 2026-03-12). F7: the session's tariff. F8: amount paid in 2025 by
# adults with no session, by their highest coded CKD stage: 1 to 3 (c_monit_S) and 4 (c_g4_S)
process_fissal_public <- \(patients_file, population_file, out_file, oficial = c(hd = 11362, dp = 943), tarifa_sesion = 285.77) {
  patients <- as.data.table(read_parquet(patients_file))
  population <- as.data.table(read_parquet(population_file))[seguro == "SIS" & edad_min >= 18]
  quintiles <- c("All", paste0("Q", 1:5))
  pick <- \(tab, q) if (q == "All") tab else tab[quintil %in% as.integer(sub("Q", "", q))]
  proxy <- "quintile of the facility's district, used as a proxy for the patient's"

  dialysis <- patients[meses_sesion >= 3]
  f1 <- rbindlist(map(quintiles, \(q) {
    k <- nrow(pick(dialysis, q))
    data.table(
      name = c("dialysis_patients", "dialysis_per_million"), quintile = q,
      estimate = c(k, 1e6 * k / pick(population, q)[, sum(personas)]), lo = NA_real_, hi = NA_real_, n = k
    )
  }))[, `:=`(
    id = "F1", subgroup = "Public hospitals",
    method = paste0(
      "Adults with haemodialysis sessions in three months or more of 2025 in FISSAL's public hospitals (rows whose amount is an exact multiple of the ",
      tarifa_sesion, "-soles session), counted and per million SIS adults of the 2025 census; ", proxy
    )
  )]
  pd <- prop.test(oficial[["dp"]], sum(oficial))
  f3 <- data.table(
    id = "F3", name = "pd_share", quintile = "All", subgroup = "All", estimate = oficial[["dp"]] / sum(oficial),
    lo = pd$conf.int[1], hi = pd$conf.int[2], n = sum(oficial),
    method = sprintf("Share of FISSAL's dialysis patients on peritoneal dialysis in 2025: %d on peritoneal dialysis (public hospitals) and %d on haemodialysis (public and private), all ages, from FISSAL's note of 2026-03-12; no file identifies peritoneal dialysis, so national only; 95%% interval of prop.test", oficial[["dp"]], oficial[["hd"]])
  )
  f7 <- data.table(
    id = "F7", name = "c_dial_S", quintile = "All", subgroup = "Public hospitals, per session", estimate = tarifa_sesion,
    lo = NA_real_, hi = NA_real_, n = patients[sesiones > 0, .N],
    method = "Tariff of a haemodialysis session paid by FISSAL to public hospitals in 2025, soles; n is the adults with sessions"
  )

  summary_of <- \(x, kind) {
    if (kind == "Mean") {
      ci <- if (uniqueN(x) > 1) t.test(x)$conf.int else c(NA_real_, NA_real_)
      data.table(estimate = mean(x), lo = ci[1], hi = ci[2], n = length(x))
    } else {
      data.table(estimate = median(x), lo = quantile(x, 0.25, names = FALSE), hi = quantile(x, 0.75, names = FALSE), n = length(x))
    }
  }
  pre <- patients[sesiones == 0]
  by_quintile <- CJ(quintile = quintiles, kind = c("Mean", "Median"), sorted = FALSE)
  f8 <- rbind(
    rbindlist(pmap(by_quintile, \(quintile, kind) rbind(
      summary_of(pick(pre, quintile)[between(estadio, 1, 3), monto], kind)[, name := "c_monit_S"],
      summary_of(pick(pre, quintile)[estadio == 4, monto], kind)[, name := "c_g4_S"]
    )[, `:=`(quintile = quintile, subgroup = kind)])),
    rbindlist(pmap(CJ(stage = 1:3, kind = c("Mean", "Median")), \(stage, kind) {
      summary_of(pre[estadio == stage, monto], kind)[, `:=`(name = "c_monit_S", quintile = "All", subgroup = paste0("Stage ", stage, ", ", tolower(kind)))]
    }))
  )[, `:=`(
    id = "F8",
    method = paste0(
      "Amount paid (MONTO_BRUTO, soles) in 2025 per adult whose highest coded CKD stage is 1 to 3 (c_monit_S) or 4 (c_g4_S) and who had no haemodialysis session, in FISSAL's public hospitals; 38% of adults have no stage recorded; mean with a 95% t interval, or median with the 25th and 75th percentiles; ",
      proxy
    )
  )]
  out <- rbind(f1, f3, f7, f8, use.names = TRUE)[, .(id, name, system = "SIS", quintile, subgroup, estimate, lo, hi, n, method, years = 2025L)]
  fwrite(suppress_small(out), out_file)
  out_file
}
