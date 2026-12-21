# EsSalud lab data is open data, but the project treats it as microdata: never print rows

# Step 4 of the analysis request from EsSalud's outpatient lab data (clean_essalud()), the "Gap" inputs
# of the statistician's sheet, by poverty quintile of the patient's home district: the district of the
# first-level facility where the patient has most tests (ties to the earliest visit), or, for patients
# seen only in hospitals, the hospital's district, flagged and left out in "Excluding hospital-only
# patients". The file holds only patients with kidney diagnoses, so counts are not prevalences. It has
# no diabetes code, so diabetes is the request's proxy: glucose of 126 mg/dL or more on two separate
# days (fasting not recorded). `anio` is the last complete year; nephrology is told by `nefrologia`,
# values of SERVICIO_HOSPITALARIO
process_essalud <- \(labs_file, facilities_file, population_file, out_file, anio = 2023L, nefrologia = character()) {
  year <- anio
  labs <- as.data.table(read_parquet(labs_file))
  facilities <- as.data.table(read_parquet(facilities_file))[, .(ipress, ubigeo, nivel, quintil)]
  labs[facilities, on = c("ipress", "ubigeo"), `:=`(nivel = i.nivel, quintil = i.quintil)]
  diabetic <- labs[glucosa >= 126, .(dias = uniqueN(fecha)), by = id_paciente][dias >= 2, id_paciente]
  labs[, diabetes := dm | id_paciente %chin% diabetic]

  # Home facility: first level first, then the hospital of patients seen only in hospitals
  visits <- labs[, .(tests = .N, first = min(fecha), primary = nivel[1] %in% "I"), by = .(id_paciente, ipress, ubigeo, quintil)]
  home <- visits[order(id_paciente, -primary, -tests, first), .SD[1], by = id_paciente][, .(id_paciente, quintil, hospital_only = !primary)]

  ordered <- labs[order(id_paciente, fecha)]
  ordered[, before := shift(cummax(tfge), fill = -Inf), by = id_paciente] # highest eGFR before each result
  first_low <- ordered[tfge < 15, .SD[1], by = id_paciente]
  starts <- first_low[year(fecha) == year & before >= 15, id_paciente]
  patients <- ordered[year(fecha) == year, .(
    edad = last(edad), sexo = last(sexo), tests = .N, last_tfge = last(tfge), last_stage = last(estadio),
    neph = any(servicio %chin% nefrologia), erc_dx = erc_dx[1], erc_tfge = erc_tfge[1], diabetes = diabetes[1]
  ), by = id_paciente][home, on = "id_paciente", nomatch = NULL]
  patients[, start := id_paciente %chin% starts]
  # Stage at detection: first result of patients first seen in 2022 or later
  newcomers <- ordered[, .SD[1], by = id_paciente][fecha >= as.Date("2022-01-01")][home, on = "id_paciente", nomatch = NULL]

  population <- as.data.table(read_parquet(population_file))[seguro == "EsSalud" & edad_min >= 18]
  quintiles <- c("All", paste0("Q", 1:5))
  subgroups <- list(
    All = \(t) rep(TRUE, nrow(t)), `18-44` = \(t) t$edad <= 44, `45-64` = \(t) between(t$edad, 45, 64), `65+` = \(t) t$edad >= 65,
    Men = \(t) t$sexo == "M", Women = \(t) t$sexo == "F", `With diabetes` = \(t) t$diabetes, `Without diabetes` = \(t) !t$diabetes,
    `Excluding hospital-only patients` = \(t) !t$hospital_only
  )
  people <- list(
    All = \(p) rep(TRUE, nrow(p)), `18-44` = \(p) p$edad_min <= 40, `45-64` = \(p) between(p$edad_min, 45, 60), `65+` = \(p) p$edad_min >= 65,
    Men = \(p) p$sexo == "Hombre", Women = \(p) p$sexo == "Mujer", `Excluding hospital-only patients` = \(p) rep(TRUE, nrow(p))
  )
  pick <- \(t, q) if (q == "All") rep(TRUE, nrow(t)) else t$quintil %in% as.integer(sub("Q", "", q))
  proportion <- \(name, x, total) {
    ci <- if (total > 0) suppressWarnings(prop.test(x, total))$conf.int else c(NA_real_, NA_real_)
    data.table(name, estimate = x / total, lo = ci[1], hi = ci[2], n = total)
  }
  count <- \(name, x) data.table(name, estimate = as.numeric(x), lo = NA_real_, hi = NA_real_, n = x)

  cells <- CJ(quintile = quintiles, subgroup = names(subgroups), sorted = FALSE)
  main <- rbindlist(pmap(cells, \(quintile, subgroup) {
    p <- patients[pick(patients, quintile) & subgroups[[subgroup]](patients)]
    newp <- newcomers[pick(newcomers, quintile) & subgroups[[subgroup]](newcomers)]
    ckd <- p[erc_dx | erc_tfge]
    rows <- list(
      count("adults_tested", nrow(p)),
      data.table(name = "tests_per_patient", estimate = median(p$tests), lo = quantile(p$tests, 0.25, names = FALSE), hi = quantile(p$tests, 0.75, names = FALSE), n = nrow(p)),
      count("ckd_patients_dx", sum(p$erc_dx)), count("ckd_patients_egfr", sum(p$erc_tfge)),
      count("kidney_failure_patients", sum(p$last_tfge < 15)), count("kidney_failure_starts", sum(p$start)),
      rbindlist(map(c("G1", "G2", "G3a", "G3b", "G4", "G5"), \(g) proportion(paste0("stage_", tolower(g)), sum(newp$estadio == g), nrow(newp))))
    )
    if (length(nefrologia) > 0) rows <- c(rows, list(proportion("neph_share", sum(ckd$neph), nrow(ckd))))
    if (subgroup %in% names(people)) {
      adults <- population[pick(population, quintile) & people[[subgroup]](population), sum(personas)]
      rows <- c(rows, list(
        data.table(name = "ckd_rate_dx", estimate = 1000 * sum(p$erc_dx) / adults, lo = NA_real_, hi = NA_real_, n = sum(p$erc_dx)),
        data.table(name = "ckd_rate_egfr", estimate = 1000 * sum(p$erc_tfge) / adults, lo = NA_real_, hi = NA_real_, n = sum(p$erc_tfge))
      ))
    }
    rbindlist(rows)[, `:=`(quintile = quintile, subgroup = subgroup)]
  }))
  # Diabetes share within each stage of the last result of the year
  stages <- CJ(quintile = quintiles, stage = c("G1", "G2", "G3a", "G3b", "G4", "G5"), sorted = FALSE)
  by_stage <- rbindlist(pmap(stages, \(quintile, stage) {
    p <- patients[pick(patients, quintile) & last_stage == stage]
    proportion("dm_share", sum(p$diabetes), nrow(p))[, `:=`(quintile = quintile, subgroup = stage)]
  }))

  base <- sprintf(
    "EsSalud outpatient creatinine results of patients with kidney diagnoses (EsSI, open data), adults; quintile of the home district: the first-level facility with most of the patient's tests, or the hospital for patients seen only in hospitals; diabetes is glucose >= 126 mg/dL on two separate days (no diabetes code in the file, fasting not recorded); not a prevalence: the file holds only patients with kidney diagnoses; %d", year
  )
  methods <- c(
    adults_tested = "Adults with a creatinine result in the year", tests_per_patient = "Creatinine results per patient in the year: median with the 25th and 75th percentiles",
    ckd_patients_dx = "Patients with a CKD code (N18, E11.2, I12, I13): every patient of the file", ckd_patients_egfr = "Patients with eGFR (CKD-EPI 2021) below 60 on two results 90 days or more apart",
    ckd_rate_dx = "Patients with a CKD code per 1,000 EsSalud adults of the 2025 census", ckd_rate_egfr = "Patients with confirmed CKD by eGFR per 1,000 EsSalud adults of the 2025 census",
    kidney_failure_patients = "Patients whose last eGFR of the year is below 15", kidney_failure_starts = "Patients whose first eGFR below 15 is in the year, after a result of 15 or more",
    stage_g1 = "Stage at detection", stage_g2 = "Stage at detection", stage_g3a = "Stage at detection", stage_g3b = "Stage at detection", stage_g4 = "Stage at detection", stage_g5 = "Stage at detection",
    dm_share = "Share with diabetes among patients whose last result of the year is in the stage of `subgroup`; 95% interval of prop.test",
    neph_share = "Share of patients with CKD (code or eGFR) with a test ordered by nephrology in the year; 95% interval of prop.test"
  )
  out <- rbind(main, by_stage, use.names = TRUE)
  out[name %like% "^stage_", years := sprintf("2022-%d", max(year(labs$fecha)))]
  out[is.na(years), years := as.character(year)]
  out[, method := fifelse(
    name %like% "^stage_",
    paste0("Distribution of the eGFR stage of the first result of patients first seen in 2022 or later (newly detected); 95% interval of prop.test; ", base),
    paste0(methods[name], "; ", base)
  )]
  out <- out[, .(id = "Gap", name, system = "EsSalud", quintile, subgroup, estimate, lo, hi, n, method, years)]
  fwrite(suppress_small(out), out_file)
  out_file
}
