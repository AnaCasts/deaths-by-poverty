# FISSAL microdata has user rights: never print rows or save them outside data/

# Step 5 of the analysis request: FISSAL services for chronic kidney disease (SIS), one row per
# service. Checks 2 and 3 of the request go to `checks_file`, written before the stops to help
# explain them. The dictionary is wrong about PERIODO: the 2022 file writes the year and the month
# without a leading zero (20221 to 202212), not aaaammdd, and the 2025 file only the year. The 2025
# file of public hospitals writes dates with a time, SEXO as Femenino or NULL (a man: each patient has
# one value and the file never writes Masculino), and ages of 124 and 125, which become missing. With
# `tarifa_sesion`, a row whose amount is an exact multiple of the haemodialysis session's tariff counts
# that many sessions; without it (clinic files), every row is one session
clean_fissal_services <- \(csv_files, out_file, checks_file, tarifa_sesion = NULL) {
  columns <- c(
    "documento_anonimizado", "periodo", "renaes", "ipress", "region", "departamento", "provincia",
    "distrito", "ubigeo", "codigo_diagnostico", "diagnosticos", "grupo_diagnosticos",
    "grupo_cobertura", "sexo", "edad", "tipo_seguro", "servicio", "fecha_atencion", "monto_bruto",
    "fecha_corte"
  )
  tab <- rbindlist(map(csv_files, \(file) {
    part <- fread(file, sep = ";", colClasses = "character", encoding = "UTF-8", showProgress = FALSE)
    setnames(part, tolower)
    missing <- setdiff(columns, names(part))
    if (length(missing) > 0) {
      stop(basename(file), " lacks the dictionary columns: ", toupper(toString(missing)))
    }
    part[, ..columns][, archivo := basename(file)]
  }))

  # The 2022 file writes dates as yyyymmdd, the file named 2026 as yyyy-mm-dd
  as_date <- \(x) as.Date(gsub("-", "", substr(x, 1, 10)), "%Y%m%d")
  tab[, `:=`(fecha = as_date(fecha_atencion), corte = as_date(fecha_corte))]
  tab[, monto := suppressWarnings(as.numeric(sub("^(-?[0-9]+),([0-9]{1,2})$", "\\1.\\2", monto_bruto)))]
  tab[, anios := fifelse(edad %like% "^[0-9]{1,3}$", suppressWarnings(as.integer(edad)), NA_integer_)]
  tab[, mes := NA_character_]
  tab[periodo %like% "^20[0-9]{2}(0?[1-9]|1[0-2])$",
      mes := sprintf("%s%02d", substr(periodo, 1, 4), as.integer(substring(periodo, 5)))]

  tab[, sexo := toupper(trimws(sexo))]
  null_is_male <- tab[, .(male = "FEMENINO" %chin% sexo & !"MASCULINO" %chin% sexo), by = archivo][male == TRUE, archivo]
  labels <- c("grupo_cobertura", "servicio", "grupo_diagnosticos", "tipo_seguro", "sexo")
  label_rows <- map(labels, \(col) {
    x <- fifelse(is.na(tab[[col]]) | trimws(tab[[col]]) == "", "(empty)", trimws(tab[[col]]))
    map(sort(unique(x)), \(label) rate(paste0(toupper(col), ": ", label), x == label))
  })
  years <- format(tab$fecha, "%Y")
  latest <- max(tab$corte, na.rm = TRUE)
  fwrite(rbindlist(c(
    list(
      rate("PERIODO is the year and a month without a leading zero (5 digits)",
           tab$periodo %like% "^20[0-9]{2}[1-9]$"),
      rate("PERIODO has 6 digits", tab$periodo %like% "^[0-9]{6}$"),
      rate("PERIODO has 8 digits (aaaammdd, as the dictionary says)", tab$periodo %like% "^[0-9]{8}$"),
      rate("PERIODO equals the month of FECHA_ATENCION", tab$mes == format(tab$fecha, "%Y%m")),
      rate("Oncology diagnosis (CIE-10 C00 to D48)",
           trimws(tab$codigo_diagnostico) %like% "^(C|D[0-3]|D4[0-8])"),
      rate("CKD diagnosis (N18, N19, E1x.2, I12, I13)",
           trimws(tab$codigo_diagnostico) %like% "^(N18|N19|I12|I13|E1[0-4]\\.?2)"),
      rate("EDAD from 0 to 120", between(tab$anios, 0, 120)),
      rate("Adults, EDAD 18 and over", tab$anios >= 18),
      rate("EDAD over 120, set to missing", tab$anios > 120),
      rate("SEXO NULL read as MASCULINO (the file writes FEMENINO and never MASCULINO)", tab$sexo == "NULL" & tab$archivo %chin% null_is_male),
      rate("MONTO_BRUTO with a decimal comma", tab$monto_bruto %like% "^-?[0-9]+,[0-9]{1,2}$"),
      rate("MONTO_BRUTO below 0", tab$monto < 0),
      rate("MONTO_BRUTO equal to 0", tab$monto == 0),
      rate("DISTRITO is valid UTF-8", validUTF8(tab$distrito))
    ),
    unlist(label_rows, recursive = FALSE),
    map(sort(unique(na.omit(years))), \(y) rate(paste("Rows in", y), years == y)),
    list(rate(paste("FECHA_CORTE is", latest), tab$corte == latest))
  )), checks_file)

  tab[sexo == "NULL" & archivo %chin% null_is_male, sexo := "MASCULINO"]
  sexes <- c(MASCULINO = "M", FEMENINO = "F", M = "M", F = "F")
  other_sexes <- setdiff(unique(tab$sexo), names(sexes))
  if (anyNA(tab$fecha)) {
    stop(sum(is.na(tab$fecha)), " values of FECHA_ATENCION are not dates (yyyymmdd or yyyy-mm-dd)")
  }
  if (anyNA(tab$monto)) stop(sum(is.na(tab$monto)), " values of MONTO_BRUTO do not parse as numbers")
  if (anyNA(tab$anios)) stop(sum(is.na(tab$anios)), " values of EDAD are not whole numbers")
  if (length(other_sexes) > 0) {
    stop("SEXO has labels other than MASCULINO, FEMENINO, M or F: ", toString(other_sexes))
  }

  tab[anios > 120, anios := NA]
  sessions <- if (is.null(tarifa_sesion)) rep(1L, nrow(tab)) else {
    k <- round(tab$monto / tarifa_sesion)
    fifelse(k >= 1 & abs(tab$monto / tarifa_sesion - k) < 2e-5, as.integer(k), 0L)
  }
  ubigeo <- trimws(tab$ubigeo)
  write_parquet(tab[, .(
    documento_anonimizado = trimws(documento_anonimizado),
    periodo = mes,
    renaes = sub("^0+", "", trimws(renaes)), # same key if a file pads it or loses its zeros
    ubigeo = fifelse(ubigeo %like% "^[0-9]{5}$", paste0("0", ubigeo), ubigeo),
    distrito = trimws(distrito),
    codigo_diagnostico = trimws(codigo_diagnostico),
    grupo_diagnosticos, grupo_cobertura, servicio, tipo_seguro,
    sexo = unname(sexes[sexo]),
    edad = anios,
    fecha_atencion = fecha,
    monto_bruto = monto,
    sesiones = sessions,
    fecha_corte = corte,
    archivo
  )], out_file)
  c(out_file, checks_file)
}
