# Outputs D1 and D7 of the statistician's sheet. D1: SINADEF deaths by department of residence and
# year, from death_cleaning()'s checks, and their ratio to the deaths RENIEC registered in 2023 (INEI),
# to show where registration is incomplete. D7: deaths with CKD on any cause line at 60 and over, by
# year, poverty quintile and insurance; per 100,000 people of 60 and over only for 2025, the year of
# the census. "Both" counts every death, whatever its insurance; residents abroad count nowhere
process_ckd_deaths <- \(deaths_file, checks_files, reniec_csv, population_file, out_file) {
  registered <- rbindlist(map(checks_files, \(f) fread(f, encoding = "UTF-8")))[check == "Deaths by department of residence"]
  reniec <- fread(reniec_csv, colClasses = list(character = "dd"), encoding = "UTF-8")
  registered[, dep := plain(valor)]
  reniec[, dep := plain(departamento)]
  d1 <- rbind(
    registered[, .(name = "deaths_registered", subgroup = paste(valor, anio), estimate = as.numeric(n), n, years = as.character(anio))],
    registered[reniec, on = "dep", nomatch = NULL][, .(
      name = "capture_vs_reniec", subgroup = paste(valor, anio), estimate = n / muertes, n, years = as.character(anio)
    )]
  )
  d1[, `:=`(
    id = "D1", system = "Both", quintile = "All", lo = NA_real_, hi = NA_real_,
    method = fifelse(
      name == "deaths_registered", "SINADEF deaths by department of residence (MINSA's open data)",
      "SINADEF deaths of the year over the deaths RENIEC registered in 2023 by department of residence (INEI, Estadisticas Vitales 2023)"
    )
  )]

  deaths <- as.data.table(read_parquet(deaths_file))[erc == TRUE & edad >= 60 & extranjero == FALSE & anio %in% 2023:2025]
  # A death in Peru with no district stays in the totals: quintile 0 marks it until the margins are summed
  deaths[, `:=`(q = fcoalesce(quintil, 0L), system = fcase(seguro == "EsSalud", "EsSalud", seguro == "SIS", "SIS", default = "Other"))]
  counts <- cube(deaths, j = .(n = sum(n)), by = c("anio", "q", "system"))[!is.na(anio)]
  counts[, `:=`(quintile = fifelse(is.na(q), "All", paste0("Q", q)), system = fcoalesce(system, "Both"))]
  grid <- CJ(anio = 2023:2025, quintile = c("All", paste0("Q", 1:5)), system = c("EsSalud", "SIS", "Both"))
  counts <- merge(grid, counts[, .(anio, quintile, system, n)], by = c("anio", "quintile", "system"), all.x = TRUE)
  counts[is.na(n), n := 0]

  population <- as.data.table(read_parquet(population_file))[edad_min >= 60]
  population[, system := fcase(seguro == "EsSalud", "EsSalud", seguro == "SIS", "SIS", default = "Other")]
  people <- cube(population, j = .(personas = sum(personas)), by = c("quintil", "system"))
  people[, `:=`(quintile = fifelse(is.na(quintil), "All", paste0("Q", quintil)), system = fcoalesce(system, "Both"))]
  rates <- counts[anio == 2025][people, on = c("quintile", "system"), nomatch = NULL]
  rates[, `:=`(
    estimate = 1e5 * n / personas, lo = 1e5 * qchisq(0.025, 2 * n) / 2 / personas,
    hi = 1e5 * qchisq(0.975, 2 * (n + 1)) / 2 / personas
  )]
  ckd <- "Deaths at 60 and over with N18, N19, E11.2, I12 or I13 on any cause line (SINADEF), by poverty quintile of the district of residence; Both counts every death, whatever its insurance; the quintile of districts created after 2017 is their district of origin's"
  d7 <- rbind(
    counts[, .(name = "ckd_deaths", system, quintile, estimate = as.numeric(n), lo = NA_real_, hi = NA_real_, n, years = as.character(anio), method = ckd)],
    rates[, .(name = "ckd_death_rate", system, quintile, estimate, lo, hi, n, years = "2025", method = paste0(ckd, "; per 100,000 people of 60 and over in the 2025 census; 95% exact Poisson interval"))]
  )
  d7[, `:=`(id = "D7", subgroup = "All")]
  out <- rbind(d1, d7, use.names = TRUE)[, .(id, name, system, quintile, subgroup, estimate, lo, hi, n, method, years)]
  fwrite(suppress_small(out), out_file)
  out_file
}
