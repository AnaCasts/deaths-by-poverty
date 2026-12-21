# Outputs D2 to D6 of the statistician's sheet, from SINADEF deaths by poverty quintile of the district
# of residence and the 2025 census: abridged life tables by quintile and sex (all insurers) and by
# quintile for EsSalud and SIS (D2, written to `life_tables_file`), the standardised mortality ratio at
# 60-84 (D3), a Gompertz fit of national rates at 60-84 (D4), life expectancy at birth and at 60 (D5)
# and health-adjusted life expectancy at birth by Sullivan's method with GBD 2023's disability for Peru
# (D6). Person-years are the 2025 population times the number of years in `anios`. Deaths with unknown
# sex or age are left out, those abroad too, and those with unknown insurance count only in "Both"
process_mortality <- \(deaths_file, population_file, yld_csv, out_file, life_tables_file, anios = 2025L) {
  groups <- c(0L, 1L, seq(5L, 85L, 5L))
  years <- if (length(anios) == 1) as.character(anios) else paste0(min(anios), "-", max(anios))
  deaths <- as.data.table(read_parquet(deaths_file))[anio %in% anios & extranjero == FALSE & !is.na(sexo) & !is.na(edad)]
  deaths[, edad_min := groups[findInterval(edad, groups)]]
  population <- as.data.table(read_parquet(population_file))
  population[, edad_min := fifelse(edad_min == 18L, 15L, edad_min)]

  # Deaths and person-years by system, quintile (0: in Peru, no district), sex and age; NA marks the
  # margins that cube() adds, which become quintile "All" and sex "All"
  by_system <- \(tab) rbind(copy(tab)[, system := "Both"], tab[seguro %in% c("EsSalud", "SIS")][, system := seguro])
  d <- by_system(deaths)[, q := fcoalesce(quintil, 0L)]
  p <- by_system(population)[, q := quintil]
  d <- cube(d, j = .(muertes = as.numeric(sum(n))), by = c("system", "q", "sexo", "edad_min"))
  p <- cube(p, j = .(poblacion = sum(personas) * length(anios)), by = c("system", "q", "sexo", "edad_min"))
  label <- \(tab) tab[!is.na(system) & !is.na(edad_min) & (is.na(q) | q > 0)][, `:=`(
    quintile = fifelse(is.na(q), "All", paste0("Q", q)), sex = fcase(is.na(sexo), "All", sexo == "Hombre", "Men", default = "Women")
  )]
  grid <- CJ(system = c("Both", "EsSalud", "SIS"), quintile = c("All", paste0("Q", 1:5)), sex = c("All", "Men", "Women"), edad_min = groups)
  cells <- merge(grid, label(d)[, .(system, quintile, sex, edad_min, muertes)], by = c("system", "quintile", "sex", "edad_min"), all.x = TRUE)
  cells <- merge(cells, label(p)[, .(system, quintile, sex, edad_min, poblacion)], by = c("system", "quintile", "sex", "edad_min"), all.x = TRUE)
  cells[is.na(muertes), muertes := 0][is.na(poblacion), poblacion := 0]

  # Life tables: by sex for all insurers, both sexes for EsSalud and SIS; only where there are people
  tables <- cells[(system == "Both" | sex == "All"), if (sum(poblacion) > 0) life_table(edad_min, muertes, poblacion), by = .(system, quintile, sex)]
  fwrite(tables[, .(system, quintile, sexo = sex, edad_min, muertes, poblacion, mx, qx, lx, Lx, ex, se)], life_tables_file)
  yld <- fread(yld_csv)[, sex := c(Hombre = "Men", Mujer = "Women", Todos = "All")[sexo]]
  tables[yld, on = c("sex", "edad_min"), yld := i.yld]
  summary <- tables[, .(
    le0 = ex[edad_min == 0], se0 = se[edad_min == 0], le60 = ex[edad_min == 60], se60 = se[edad_min == 60],
    qale = sum(Lx * (1 - yld)) / lx[edad_min == 0], deaths = sum(muertes)
  ), by = .(system, quintile, sex)]

  base <- sprintf(
    "SINADEF deaths of %s by poverty quintile of the district of residence over the 2025 census population times %d year(s); deaths with unknown sex or age, or abroad, are left out, and by insurer those with unknown insurance; SINADEF misses deaths, more in rural areas",
    years, length(anios)
  )
  d2 <- data.table(
    name = "life_tables", system = "Both", quintile = "All", sex = "All", estimate = as.numeric(nrow(unique(tables[, .(system, quintile, sex)]))),
    lo = NA_real_, hi = NA_real_, n = sum(cells[system == "Both" & quintile == "All" & sex == "All", muertes]),
    method = paste0("Abridged life tables (Chiang), ages 0, 1-4, 5-9, ..., 85+, by quintile and sex for all insurers and by quintile for EsSalud and SIS, in life_tables.csv; ", base)
  )
  d5 <- rbind(
    summary[, .(name = "le0", system, quintile, sex, estimate = le0, lo = le0 - 1.96 * se0, hi = le0 + 1.96 * se0, n = deaths)],
    summary[, .(name = "le60", system, quintile, sex, estimate = le60, lo = le60 - 1.96 * se60, hi = le60 + 1.96 * se60, n = deaths)]
  )[, method := paste0("Life expectancy from the abridged life tables, 95% interval by Chiang's variance; ", base)]
  d6 <- summary[, .(
    name = "qale", system, quintile, sex, estimate = qale, lo = (le0 - 1.96 * se0) * qale / le0, hi = (le0 + 1.96 * se0) * qale / le0, n = deaths,
    method = paste0("Health-adjusted life expectancy at birth (Sullivan): years lived times 1 minus GBD 2023's years lived with disability per person for Peru by age and sex, the same for every quintile; the interval scales life expectancy's; a QALY version needs quality-of-life norms not yet chosen; ", base)
  )]

  # D3: observed deaths at 60-84 over those expected at national rates by age and sex of the same system
  old <- cells[between(edad_min, 60, 80) & sex != "All"]
  old[old[quintile == "All"], on = c("system", "sex", "edad_min"), rate := fifelse(i.poblacion > 0, i.muertes / i.poblacion, 0)]
  d3 <- old[quintile != "All", .(observed = sum(muertes), expected = sum(poblacion * rate)), by = .(system, quintile)][, .(
    name = "mort_mult", system, quintile, sex = "All", estimate = observed / expected,
    lo = qchisq(0.025, 2 * observed) / 2 / expected, hi = qchisq(0.975, 2 * (observed + 1)) / 2 / expected, n = observed,
    method = paste0("Standardised mortality ratio at 60-84: deaths over those expected at the national rates by five-year age group and sex of the same insurance group; 95% exact Poisson interval; ", base)
  )]

  # D4: log rate on the middle age of each five-year group from 60 to 84
  fit_data <- cells[system == "Both" & quintile == "All" & sex == "All" & between(edad_min, 60, 80) & poblacion > 0][, edad := edad_min + 2.5]
  fit <- glm(muertes ~ edad + offset(log(poblacion)), family = quasipoisson(), data = fit_data)
  coefs <- summary(fit)$coefficients
  gompertz <- "Gompertz fit of national death rates at 60-84, five-year groups at their middle age: rate = gomp_a * exp(gomp_b * age), so gomp_a is the rate at age 0 of the fitted line; quasi-Poisson regression, 95% Wald interval; "
  d4 <- data.table(
    name = c("gomp_a", "gomp_b"), system = "Both", quintile = "All", sex = "All",
    estimate = c(exp(coefs[1, 1]), coefs[2, 1]),
    lo = c(exp(coefs[1, 1] - 1.96 * coefs[1, 2]), coefs[2, 1] - 1.96 * coefs[2, 2]),
    hi = c(exp(coefs[1, 1] + 1.96 * coefs[1, 2]), coefs[2, 1] + 1.96 * coefs[2, 2]),
    n = sum(fit_data$muertes), method = paste0(gompertz, base)
  )

  out <- rbind(
    d2[, id := "D2"], d3[, id := "D3"], d4[, id := "D4"], d5[, id := "D5"], d6[, id := "D6"], use.names = TRUE
  )[, .(id, name, system, quintile, subgroup = sex, estimate, lo, hi, n, method, years = years)]
  fwrite(suppress_small(out), out_file)
  c(out_file, life_tables_file)
}
