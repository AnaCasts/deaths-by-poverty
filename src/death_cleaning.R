# SINADEF microdata: never print rows or save them outside data/

# Step 7 of the analysis request: one row per death in the years of `expected`. Output 7e counts
# chronic kidney disease (CKD) when N18, N19, E11.2, I12 or I13 is on any cause line, A to F. That
# over-counts on purpose until certification errors are corrected. Labels follow MINSA's dictionary,
# .claude/sinadef-dictionary/DICCIONARIO DATOS ABIERTOS.pdf. Checks go to `checks_file` before the
# stops, to help explain them. `expected` holds the deaths per year and the deaths whose last coded
# line is N17-N19, published by the Observatorio de Mortalidad del Peru from MINSA's file of
# 2026-12-02 (data/processed/datos.json in github.com/unimauro/mortalidad-peru)
death_cleaning <- \(
  sinadef_csv, out_file, checks_file,
  expected = data.table(
    anio = 2023:2025, muertes = c(128064L, 158563L, 169713L), renal = c(3955L, 4838L, 5093L)
  )
) {
  causes <- paste0("CAUSA_", LETTERS[1:6], "_CIEX")
  columns <- c(
    "ANIO", "TIPO_SEGURO", "SEXO", "TIEMPO_EDAD", "EDAD", "COD_UBIGEO_DOMICILIO", "PAIS_DOMICILIO",
    "DEPARTAMENTO_DOMICILIO", "PROVINCIA_DOMICILIO", "DISTRITO_DOMICILIO", causes
  )
  missing <- setdiff(columns, names(fread(sinadef_csv, nrows = 0)))
  if (length(missing) > 0) stop(basename(sinadef_csv), " lacks the columns: ", toString(missing))

  # fread warnings can quote rows, so they are muffled. A malformed line that stops fread early
  # stops the run instead, because the yearly totals below would miss a loss under 1%
  deaths <- withCallingHandlers(
    fread(
      sinadef_csv, select = columns, colClasses = "character", encoding = "UTF-8", showProgress = FALSE
    ),
    warning = \(w) {
      if (startsWith(conditionMessage(w), "Stopped early")) {
        stop("fread stopped early on a malformed line of ", basename(sinadef_csv),
             ", so the rows after it would be lost", call. = FALSE)
      }
      invokeRestart("muffleWarning")
    }
  )
  setnames(deaths, tolower)
  deaths[, anio := suppressWarnings(as.integer(anio))]
  deaths <- deaths[anio %in% expected$anio]

  # Labels as the dictionary writes them, counted before they are grouped. A blank is missing
  labels <- c("tipo_seguro", "sexo", "tiempo_edad")
  deaths[, (labels) := map(.SD, \(x) {
    x <- toupper(trimws(x))
    fifelse(x == "", NA_character_, x)
  }), .SDcols = labels]
  label_checks <- rbindlist(map(labels, \(col) {
    deaths[, .(n = .N), keyby = .(anio, valor = get(col))][, check := toupper(col)]
  }))

  # Groups of the request: EsSalud, SIS, other and none
  seguros <- c(
    ESSALUD = "EsSalud", SIS = "SIS", `SANIDAD EP` = "Otro", `SANIDAD FAP` = "Otro",
    `SANIDAD NAVAL` = "Otro", `SANIDAD PNP` = "Otro", PRIVADOS = "Otro", SOAT = "Otro", OTROS = "Otro",
    USUARIO = "Ninguno", EXONERADO = "Ninguno", # they pay the bill or are exempt: no insurance
    IGNORADO = NA, `SIN REGISTRO` = NA
  )
  sexos <- c(MASCULINO = "Hombre", FEMENINO = "Mujer", INDETERMINADO = NA, `SIN REGISTRO` = NA)
  anos <- "A\u00d1OS"
  unidades <- c(anos, "MESES", "DIAS", "HORAS", "MINUTOS", "SEGUNDOS", "IGNORADO", "SIN REGISTRO")
  known <- rbindlist(imap(
    list(tipo_seguro = names(seguros), sexo = names(sexos), tiempo_edad = unidades),
    \(valor, col) data.table(check = toupper(col), valor)
  ))
  # A label outside the dictionary with fewer than 10 deaths may be free text, so it is never shown
  unknown <- label_checks[!is.na(valor), .(n = sum(n)), by = .(check, valor)][!known, on = .(check, valor)]
  label_checks[unknown[n < 10], on = .(check, valor), valor := "(rare label)"]

  deaths[, `:=`(seguro = unname(seguros[tipo_seguro]), sexo = unname(sexos[sexo]))]
  # Whole years: 18 months is 1 year, and an unknown unit is an unknown age, never 0
  deaths[, edad := suppressWarnings(as.integer(edad))]
  deaths[, edad := fcase(
    tiempo_edad == anos, edad,
    tiempo_edad == "MESES", edad %/% 12L,
    tiempo_edad == "DIAS", edad %/% 365L,
    tiempo_edad %in% c("HORAS", "MINUTOS", "SEGUNDOS"), 0L
  )]
  deaths[!between(edad, 0L, 120L), edad := NA]

  # Codes come with or without a dot or spaces. Blanks such as SIN REGISTRO or "-" become missing
  causas <- paste0("causa_", letters[1:6])
  setnames(deaths, tolower(causes), causas)
  deaths[, (causas) := map(.SD, \(x) {
    x <- gsub("[^A-Z0-9]", "", toupper(x))
    fifelse(x %like% "^[A-Z][0-9]{2}", x, NA_character_)
  }), .SDcols = causas]
  deaths[, erc := reduce(map(.SD, \(x) x %like% "^(N18|N19|E112|I12|I13)"), `|`), .SDcols = causas]
  last_code <- deaths[, fcoalesce(causa_f, causa_e, causa_d, causa_c, causa_b, causa_a)]
  renal <- last_code %like% "^N1[789]" # the Observatorio's "renal_cronica" group

  flag <- \(check, x) {
    data.table(anio = deaths$anio, x)[, .(n = sum(x)), keyby = anio][, `:=`(check = check, valor = NA)]
  }
  checks <- rbind(
    deaths[, .(n = .N), keyby = .(anio, valor = departamento_domicilio)][
      , check := "Deaths by department of residence"
    ],
    label_checks,
    flag("Deaths with no valid ICD-10 code on any line", is.na(last_code)),
    flag("Deaths with unknown age", is.na(deaths$edad)),
    flag("CKD deaths, any line A-F", deaths$erc),
    flag("Deaths whose last coded line is N17-N19", renal),
    use.names = TRUE
  )
  checks[between(n, 1L, 9L), n := NA] # suppressed, as the request asks of anything shared
  fwrite(checks[, .(check, valor, anio, n)], checks_file)

  if (nrow(unknown) > 0) {
    stop(
      "labels not in the SINADEF dictionary, add them to death_cleaning(): ",
      paste(c(
        unknown[n >= 10, paste(check, valor)],
        unknown[n < 10, .N, by = check][
          , paste0(check, " ", N, " rare label(s) with fewer than 10 deaths, not shown")
        ]
      ), collapse = "; ")
    )
  }
  got <- data.table(anio = deaths$anio, renal)[, .(n_muertes = .N, n_renal = sum(renal)), keyby = anio]
  compared <- got[expected, on = "anio"] # every expected year, also one with no rows
  compared[is.na(n_muertes), `:=`(n_muertes = 0L, n_renal = 0L)]
  off <- compared[abs(n_muertes - muertes) > 0.01 * muertes | abs(n_renal - renal) > 0.1 * renal]
  if (nrow(off) > 0) {
    stop(
      "SINADEF counts differ from the Observatorio de Mortalidad del Peru's (deaths by more than 1%, ",
      "deaths whose last coded line is N17-N19 by more than 10%): ",
      off[, paste0(
        anio, " has ", n_muertes, " deaths and ", n_renal, " with N17-N19, expected ", muertes,
        " and ", renal, collapse = "; "
      )],
      ". If MINSA revised these years, update `expected` in death_cleaning()"
    )
  }

  write_parquet(deaths[, .(
    anio, sexo, edad, seguro, cod_ubigeo_domicilio, pais_domicilio, departamento_domicilio,
    provincia_domicilio, distrito_domicilio, causa_a, causa_b, causa_c, causa_d, causa_e, causa_f, erc
  )], out_file)
  c(out_file, checks_file)
}
