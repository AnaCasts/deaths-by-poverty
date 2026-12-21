# EsSalud lab data is open data, but the project treats it as microdata: never print rows or save them
# outside data/

# Steps 1 and 2 of the analysis request: outpatient creatinine and glucose results of patients with
# kidney-related diagnoses, from EsSalud's EsSI (dictionary in .claude/essalud-dictionary/). Writes one
# row per patient and day with a creatinine result, its eGFR (CKD-EPI 2021) and stage, and flags per
# patient. The Step 1 profile goes to `profile_file` before any stop, to help explain it, and the Step 2
# exclusion flow to `flow_file`. A row holds two results in either order, so each test is found by its
# name. Diagnosis flags look at all of a patient's rows, before any exclusion
clean_essalud <- \(csv, out_file, profile_file, flow_file) {
  columns <- c(
    "FECHA_CORTE", "DEPARTAMENTO", "PROVINCIA", "DISTRITO", "UBIGEO", "RED", "IPRESS", "ID_PACIENTE",
    "EDAD_PACIENTE", "SEXO_PACIENTE", "EDAD_MEDICO", "ID_MEDICO", "COD_DIAG", "DIAGNOSTICO",
    "AREA_HOSPITALARIA", "SERVICIO_HOSPITALARIO", "ACTIVIDAD_HOSPITALARIA", "FECHA_MUESTRA",
    "FEC_RESULTADO_1", "PROCEDIMIENTO_1", "RESULTADO_1", "UNIDADES_1", "FEC_RESULTADO_2",
    "PROCEDIMIENTO_2", "RESULTADO_2", "UNIDADES_2"
  )
  missing <- setdiff(columns, toupper(trimws(names(fread(csv, sep = ";", nrows = 0)))))
  if (length(missing) > 0) stop(basename(csv), " lacks the dictionary columns: ", toString(missing))

  # fread warnings can quote rows, so they are muffled, but a malformed line that stops it early
  # stops the run, because the rows after it would be lost
  tab <- withCallingHandlers(
    fread(csv, sep = ";", colClasses = "character", encoding = "UTF-8", showProgress = FALSE),
    warning = \(w) {
      if (startsWith(conditionMessage(w), "Stopped early")) {
        stop("fread stopped early on a malformed line of ", basename(csv), call. = FALSE)
      }
      invokeRestart("muffleWarning")
    }
  )
  setnames(tab, toupper(trimws(names(tab))))
  tab <- tab[, ..columns]
  # Text is UTF-8 unless it does not parse as such, then Latin-1. A blank is missing
  tab[, (columns) := map(.SD, \(x) {
    if (!all(validUTF8(x))) x <- iconv(x, "latin1", "UTF-8")
    x <- trimws(x)
    fifelse(x == "", NA_character_, x)
  }), .SDcols = columns]

  pick <- \(pattern, what) fcase(
    toupper(tab$PROCEDIMIENTO_1) %like% pattern, tab[[paste0(what, "_1")]],
    toupper(tab$PROCEDIMIENTO_2) %like% pattern, tab[[paste0(what, "_2")]],
    default = NA_character_
  )
  number <- \(x) suppressWarnings(as.numeric(sub(",", ".", x, fixed = TRUE)))
  unit <- \(x) gsub("\\s", "", tolower(x))
  as_date <- \(x) {
    x <- gsub("-", "", substr(x, 1, 10))
    as.Date(fifelse(x %like% "^[0-9]{8}$", x, NA_character_), "%Y%m%d")
  }
  sexes <- c(MASCULINO = "M", M = "M", HOMBRE = "M", FEMENINO = "F", F = "F", MUJER = "F")
  tab[, `:=`(
    cr = number(pick("CREAT", "RESULTADO")), cr_unit = unit(pick("CREAT", "UNIDADES")),
    gl = number(pick("GLUC", "RESULTADO")), gl_unit = unit(pick("GLUC", "UNIDADES")),
    fecha = as_date(FECHA_MUESTRA),
    sexo = unname(sexes[toupper(SEXO_PACIENTE)]),
    edad = suppressWarnings(fifelse(EDAD_PACIENTE %like% "^[0-9]{1,3}$", as.integer(EDAD_PACIENTE), NA_integer_)),
    cod = gsub("[^A-Z0-9]", "", toupper(COD_DIAG))
  )]

  # Step 1 profile, one row per check and value. Counts from 1 to 9 are blanked
  by_value <- \(check, value) {
    tab[, .(registros = .N, pacientes = uniqueN(ID_PACIENTE)), keyby = .(valor = value)][, check := check][]
  }
  one <- \(check, valor = NA, registros = NA_integer_, pacientes = NA_integer_) {
    data.table(check, valor = as.character(valor), registros, pacientes)
  }
  pct <- \(x, p) paste(format(round(quantile(x, p, na.rm = TRUE), 2), trim = TRUE), collapse = " / ")
  creat <- tab[!is.na(cr)]
  dated <- tab[!is.na(fecha)]
  gaps <- unique(creat[!is.na(fecha), .(ID_PACIENTE, fecha)])[order(ID_PACIENTE, fecha)][
    , .(dias = as.numeric(diff(fecha))), by = ID_PACIENTE
  ]$dias
  ids <- dated[, .(ipress = uniqueN(IPRESS), red = uniqueN(RED), anios = uniqueN(year(fecha))), by = ID_PACIENTE]
  first_month <- \(check, by) {
    dated[, .(registros = .N, pacientes = uniqueN(ID_PACIENTE), mes = format(min(fecha), "%Y-%m")), keyby = by][
      , .(check, valor = paste0(do.call(paste, c(.SD, sep = " / ")), ": ", mes), registros, pacientes),
      .SDcols = by
    ]
  }
  profile <- rbindlist(list(
    # 1. Size and coverage
    by_value("FECHA_CORTE", tab$FECHA_CORTE),
    one("FECHA_MUESTRA, first and last", paste(min(dated$fecha), max(dated$fecha))),
    one("Records", NA, nrow(tab), uniqueN(tab$ID_PACIENTE)),
    one("Doctors (ID_MEDICO)", uniqueN(tab$ID_MEDICO)),
    one("Facilities (IPRESS)", uniqueN(tab$IPRESS)),
    one("Networks (RED)", uniqueN(tab$RED)),
    by_value("Records by year of FECHA_MUESTRA", format(tab$fecha, "%Y")),
    # 2. EsSI rollout
    first_month("First month with data, network", "RED"),
    first_month("First month with data, facility", c("RED", "IPRESS")),
    # 3. Diagnosis codes
    by_value("COD_DIAG", tab$cod),
    by_value("CKD code (N18, E11.2, I12, I13)", tab$cod %like% "^(N18|E112|I12|I13)"),
    by_value("Diabetes code (E10-E14)", tab$cod %like% "^E1[0-4]"),
    by_value("Hypertension code (I10-I15)", tab$cod %like% "^I1[0-5]"),
    # 4. Procedures, and whether albuminuria ever appears
    by_value("PROCEDIMIENTO_1", toupper(tab$PROCEDIMIENTO_1)),
    by_value("PROCEDIMIENTO_2", toupper(tab$PROCEDIMIENTO_2)),
    by_value(
      "Albuminuria test (ALBUM, UACR, RAC)",
      paste(tab$PROCEDIMIENTO_1, tab$PROCEDIMIENTO_2) %ilike% "ALBUM|UACR|\\bRAC\\b"
    ),
    # 5. Units and distributions
    by_value("Creatinine unit", tab$cr_unit),
    by_value("Glucose unit", tab$gl_unit),
    creat[, .(check = "Creatinine percentiles 1/5/25/50/75/95/99, by unit", valor = paste0(cr_unit, ": ", pct(cr, c(.01, .05, .25, .5, .75, .95, .99))), registros = .N, pacientes = uniqueN(ID_PACIENTE)), by = cr_unit][, !"cr_unit"],
    tab[!is.na(gl), .(check = "Glucose percentiles 1/5/25/50/75/95/99, by unit", valor = paste0(gl_unit, ": ", pct(gl, c(.01, .05, .25, .5, .75, .95, .99))), registros = .N, pacientes = uniqueN(ID_PACIENTE)), by = gl_unit][, !"gl_unit"],
    # 6. Patient ID across facilities, networks and years
    one("Patients seen at more than one facility", NA, NA, ids[ipress > 1, .N]),
    one("Patients seen in more than one network", NA, NA, ids[red > 1, .N]),
    one("Patients seen in more than one year", NA, NA, ids[anios > 1, .N]),
    # 7. Tests per patient and time between them
    one("Creatinine results per patient, percentiles 25/50/75/95", pct(creat[, .N, by = ID_PACIENTE]$N, c(.25, .5, .75, .95))),
    one("Days between a patient's creatinine results, percentiles 25/50/75", pct(gaps, c(.25, .5, .75))),
    # 8. Missing values and duplicates
    rbindlist(map(columns, \(col) one("Missing values", col, sum(is.na(tab[[col]]))))),
    one("Creatinine results that repeat a patient and day", NA, sum(duplicated(creat[!is.na(fecha)], by = c("ID_PACIENTE", "fecha")))),
    # Labels the cleaning depends on
    by_value("SEXO_PACIENTE", toupper(tab$SEXO_PACIENTE)),
    by_value("SERVICIO_HOSPITALARIO", tab$SERVICIO_HOSPITALARIO)
  ), use.names = TRUE)
  profile[between(registros, 1, 9), registros := NA][between(pacientes, 1, 9), pacientes := NA]
  fwrite(profile[, .(check, valor, registros, pacientes)], profile_file)

  # Creatinine in mg/dL: a blank unit is taken as mg/dL, and umol/L divides by 88.4
  factors <- setNames(c(1, rep(1 / 88.4, 3)), c("mg/dl", "umol/l", "\u00b5mol/l", "\u03bcmol/l")) # micro sign, mu
  units <- setdiff(unique(creat$cr_unit), c(names(factors), NA))
  labels <- setdiff(unique(toupper(tab$SEXO_PACIENTE)), c(names(sexes), NA))
  dates <- tab[!is.na(FECHA_MUESTRA) & is.na(fecha), .N]
  problems <- c(
    if (length(units) > 0) paste0("creatinine units not handled: ", toString(units)),
    if (length(labels) > 0) paste0("SEXO_PACIENTE labels not handled: ", toString(labels)),
    if (dates > 0) paste0(dates, " values of FECHA_MUESTRA are not dates (yyyymmdd or yyyy-mm-dd)")
  )
  if (length(problems) > 0) stop(paste(problems, collapse = "; "), ". See ", basename(profile_file))

  flags <- tab[, .(
    dm = any(cod %like% "^E1[0-4]"), hta = any(cod %like% "^I1[0-5]"),
    erc_dx = any(cod %like% "^(N18|E112|I12|I13)")
  ), by = ID_PACIENTE]
  # Glucose in mg/dL: mmol/L (written "mmol/lt" in the file) times 18.016. Other units are missing
  glucose <- c(`mg/dl` = 1, `mmol/l` = 18.016, `mmol/lt` = 18.016)
  tab[, `:=`(
    creatinina = cr * fcoalesce(unname(factors[cr_unit]), 1),
    glucosa = gl * fifelse(is.na(gl_unit), 1, unname(glucose[gl_unit]))
  )]

  # Step 2 exclusions, in the request's order. Of two results on one day, the first in the file stays
  step <- \(regla, x) data.table(regla, registros = nrow(x), pacientes = uniqueN(x$ID_PACIENTE))
  dated_creat <- tab[!is.na(creatinina) & !is.na(fecha)]
  adults <- dated_creat[edad >= 18 & !is.na(sexo)]
  plausible <- adults[between(creatinina, 0.2, 20)]
  daily <- unique(plausible, by = c("ID_PACIENTE", "fecha"))
  fwrite(rbind(
    step("All records", tab),
    step("With a creatinine result and a sample date", dated_creat),
    step("Adults 18 and over, sex recorded", adults),
    step("Creatinine 0.2 to 20 mg/dL", plausible),
    step("One creatinine result per patient and day (the first)", daily)
  ), flow_file)

  daily[, tfge := egfr(creatinina, edad, sexo)]
  daily[, estadio := as.character(cut(
    tfge, c(-Inf, 15, 30, 45, 60, 90, Inf), right = FALSE, labels = c("G5", "G4", "G3b", "G3a", "G2", "G1")
  ))]
  # Confirmed CKD by eGFR: two results below 60 at least 90 days apart
  daily[, erc_tfge := {
    low <- fecha[tfge < 60]
    length(low) > 1 && as.numeric(max(low) - min(low)) >= 90
  }, by = ID_PACIENTE]
  daily[flags, on = "ID_PACIENTE", `:=`(dm = i.dm, hta = i.hta, erc_dx = i.erc_dx)]
  out <- daily[, .(
    id_paciente = ID_PACIENTE, fecha, edad, sexo, creatinina, tfge, estadio, glucosa, red = RED,
    ipress = IPRESS, ubigeo = fifelse(UBIGEO %like% "^[0-9]{5}$", paste0("0", UBIGEO), UBIGEO),
    servicio = SERVICIO_HOSPITALARIO, dm, hta, erc_dx, erc_tfge, covid = year(fecha) %in% 2020:2021
  )]
  setorder(out, id_paciente, fecha)
  write_parquet(out, out_file)
  c(out_file, profile_file, flow_file)
}
