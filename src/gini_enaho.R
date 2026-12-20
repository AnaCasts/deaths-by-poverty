# ENAHO has no Gini or wealth quintile variable. Both are built here from real
# spending and income per person
gini_enaho <- \(enaho_file, deflator_dta, out_file) {
  stopifnot(all.equal(gini(5:1, rep(1, 5)), 1 / 3))

  households <- as.data.table(read_parquet(
    enaho_file,
    col_select = c(
      "conglome", "vivienda", "hogar", "ubigeo", "dominio", "estrato",
      "mieperho", "factor07", "gashog2d", "inghog1d"
    )
  ))
  households <- unique(households, by = c("conglome", "vivienda", "hogar"))[!is.na(gashog2d)]
  stopifnot(!anyNA(households))

  # Real values per person and month at Lima prices, following INEI's
  # data/enaho-2025/Gasto2025/01_ConstrVarGastoIngreso2015-2025.do
  # Its price indices (i00 to i08) all equal 1 in 2025, so its sums by spending group
  # and income source reduce to the household totals gashog2d and inghog1d
  deflator <- haven::read_dta(deflator_dta)
  households[, area := fifelse(dominio == 8 | estrato <= 5, 1, 2)] # 1 urban, 2 rural
  households[, dominio_a := fifelse(
    dominio == 8, 17, # Lima Metropolitana
    fifelse(
      dominio == 7 & substr(ubigeo, 1, 2) %in% c("16", "17", "25"), 14 + area, # low jungle
      2 * (dominio - 1) + area
    )
  )]
  households[, ld := deflator$ld[match(dominio_a, deflator$dominioA)]]
  households[, gasto_pc := gashog2d / (12 * mieperho * ld)]
  households[, ingreso_pc := inghog1d / (12 * mieperho * ld)]
  households[, personas := factor07 * mieperho]

  # National means in INEI's report "Evolucion de la Pobreza Monetaria 2016-2025"
  stopifnot(
    all.equal(households[, weighted.mean(gasto_pc, personas)], 920, tolerance = 0.01),
    all.equal(households[, weighted.mean(ingreso_pc, personas)], 1252, tolerance = 0.01)
  )

  # shortcut: direct estimates, ENAHO is representative by department and not by district,
  # use small area estimation when every district or a precise Gini is needed
  districts <- households[, .(
    gini_gasto = gini(gasto_pc, personas),
    gini_ingreso = gini(ingreso_pc, personas),
    gasto_pc = weighted.mean(gasto_pc, personas),
    ingreso_pc = weighted.mean(ingreso_pc, personas),
    personas = sum(personas),
    n_hogares = .N,
    n_conglomerados = uniqueN(conglome)
  ), by = ubigeo][order(gasto_pc)]

  # Quintiles of spending, which INEI uses for monetary poverty. 1 is the poorest
  # Each one holds 20% of people, not 20% of districts
  districts[, quintil := ceiling(5 * (cumsum(personas) - personas / 2) / sum(personas))]

  write_parquet(districts[, !"personas"], out_file)
  out_file
}
