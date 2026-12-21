# The statistician's sheet (.claude/Statistician outputs poverty map, census, SINADEF, FISSAL.xlsx) in
# one long CSV with the sheet's columns and one PDF of kable tables. Reads the sheet's index of outputs
# and the long-format CSVs of every step, applies the suppression rule again and formats: it computes
# nothing new. Transplant outputs (F6, F9) are out of scope. An output with no rows yet is "Pending".
# ENDES keeps the request's row codes: S01 is prev_dm and the 6b. row of S02 is prev_htn
results <- \(index_xlsx, csv_files, out_csv, out_pdf) {
  index <- as.data.table(readxl::read_excel(index_xlsx, sheet = "Outputs"))[
    !ID %in% c("F6", "F9"), .(id = ID, output = Output, input = `Model input`, priority = Priority)
  ]
  read_long <- \(f) {
    text <- c("system", "quintile", "subgroup", "method", "years")
    tab <- suppressWarnings(fread(f, colClasses = list(character = text), encoding = "UTF-8"))
    if ("param_id" %in% names(tab)) {
      tab <- tab[param_id == "S01" | (param_id == "S02" & method %like% "^6b\\.")]
      tab[, `:=`(id = "Gap", name = fifelse(param_id == "S01", "prev_dm", "prev_htn"))]
    }
    tab[, .(
      id, name, system, quintile, subgroup, estimate = as.numeric(estimate), lo = as.numeric(lo),
      hi = as.numeric(hi), n = as.numeric(n), method, years
    )]
  }
  all <- suppress_small(rbindlist(map(csv_files, read_long))[!id %in% c("F6", "F9")])
  fwrite(all[, .(
    name, system, quintile = fifelse(quintile == "All", "all", sub("^Q", "", quintile)), subgroup, estimate,
    lo, hi, n, method, years
  )], out_csv)

  # Cells: estimate (95% interval), "<10" when suppressed and a dash when there is no number
  fmt_of <- c(
    share_lima_metro = "pct", share_essalud = "pct", share_sis = "pct", popshare = "pct", moved_5y = "pct",
    mort_dial = "pct", pd_share = "pct", p_krt = "pct", prev_dm = "pct", prev_htn = "pct", stage_g1 = "pct",
    stage_g2 = "pct", stage_g3a = "pct", stage_g3b = "pct", stage_g4 = "pct", stage_g5 = "pct", dm_share = "pct",
    neph_share = "pct", mort_mult = "ratio", capture_vs_reniec = "ratio", le0 = "dec1", le60 = "dec1",
    qale = "dec1", poverty_min = "dec1", poverty_max = "dec1", ckd_death_rate = "dec1", ckd_rate_dx = "dec1",
    ckd_rate_egfr = "dec1", tests_per_patient = "dec1", gomp_a = "sci", gomp_b = "dec4", c_dial_S = "soles",
    c_monit_S = "soles", c_g4_S = "soles"
  )
  unit_of <- c(
    le0 = "years", le60 = "years", qale = "years", poverty_min = "% poor", poverty_max = "% poor",
    ckd_death_rate = "per 100,000", ckd_rate_dx = "per 1,000", ckd_rate_egfr = "per 1,000", tests_per_patient = "tests",
    gomp_a = "per year", gomp_b = "per year of age", dialysis_per_million = "per million", dialysis_starts = "per year",
    mort_mult = "ratio", capture_vs_reniec = "ratio", c_dial_S = "soles", c_monit_S = "soles", c_g4_S = "soles",
    districts_with_quintile = "districts", new_districts = "districts", districts = "districts",
    districts_changed = "districts", life_tables = "tables"
  )
  all[, fmt := fcoalesce(unname(fmt_of[name]), "count")]
  all[, unit := fcoalesce(unname(unit_of[name]), fifelse(fmt == "pct", "%", "count"))]
  num <- \(x, f) {
    f <- rep_len(f, length(x))
    fcase(
      is.na(x), NA_character_,
      f == "pct", formatC(100 * x, format = "f", digits = 1),
      f == "ratio", formatC(x, format = "f", digits = 2),
      f == "dec1", formatC(x, format = "f", digits = 1, big.mark = ","),
      f == "dec4", formatC(x, format = "f", digits = 4),
      f == "sci", formatC(x, format = "e", digits = 2),
      f == "soles" & abs(x) < 1000, formatC(x, format = "f", digits = 2, big.mark = ","),
      default = formatC(x, format = "f", digits = 0, big.mark = ",")
    )
  }

  dash <- "\u2013"
  all[, cell := fcase(
    !is.na(estimate) & !is.na(lo) & !is.na(hi), paste0(num(estimate, fmt), " (", num(lo, fmt), dash, num(hi, fmt), ")"),
    !is.na(estimate), num(estimate, fmt),
    is.na(n), "<10",
    default = dash
  )]
  all[, pos := match(id, c(index$id, "Gap"))]
  sensitivity <- all[, subgroup %in% c("Lower bound", "Upper bound", "By department", "Excluding hospital-only patients") |
    subgroup %like% "^2024 check" | years == "2023-2025"]
  personal <- all[, subgroup %like% "^(Men|Women)( |$)" | subgroup %like% "^([0-9]{2}-[0-9]{2}|65\\+)$"]
  ends <- c("prev_dm", "prev_htn")
  by_quintile <- c("P3", "R3", "R4", "R5", "D3", "D7", "D8", "F1", "F2", "F4", "F5", "F7", "F8")

  quintiles <- c("All", paste0("Q", 1:5))
  wide <- \(rows) {
    w <- dcast(
      rows, pos + id + name + system + subgroup + years + unit ~ quintile, value.var = "cell",
      fun.aggregate = \(x) x[1], fill = dash
    )
    missing <- setdiff(quintiles, names(w))
    if (length(missing) > 0) w[, (missing) := dash]
    setorder(w, pos, name, system, subgroup, years)
    w[, c("id", "name", "system", "subgroup", "years", "unit", quintiles), with = FALSE]
  }
  narrow <- c(name = "3.3cm", subgroup = "2.5cm")
  latex <- \(df, caption, note = NULL, widths = c()) {
    if (is.null(df) || nrow(df) == 0) df <- data.table(Note = "No rows yet")
    k <- kableExtra::kbl(df, format = "latex", booktabs = TRUE, longtable = TRUE, caption = caption, escape = TRUE, linesep = "")
    k <- kableExtra::kable_styling(k, latex_options = "repeat_header", font_size = 7)
    k <- reduce(names(widths), \(acc, col) {
      kableExtra::column_spec(acc, which(names(df) == col), width = widths[[col]])
    }, .init = k)
    if (!is.null(note)) k <- kableExtra::footnote(k, general = note, threeparttable = TRUE, general_title = "Note: ")
    k
  }

  status <- data.table(
    id = c("P1", "P2", "P3", "P4", "R1", "R2", "R3", "R4", "R5", "D1", "D2", "D3", "D4", "D5", "D6", "D7", "D8", "F1", "F2", "F3", "F4", "F5", "F7", "F8"),
    status = c(
      "Complete", "Complete", "Partial", rep("Complete", 6), "Complete", "Complete", "Complete", "Complete", "Complete",
      "Partial", "Complete", "Partial", "Partial", "Partial", "Partial", "Partial", "Partial", "Partial", "Complete"
    ),
    note = c(
      "Separate file: district_quintile.csv", "19 districts take the values of their district of origin",
      "No coast, highlands or jungle share: no official classification by district", rep("Population from the 2025 census", 6),
      "2023 is incomplete, more so in poor departments",
      "Separate file: life_tables.csv; deaths with unknown insurance are left out by insurer",
      "Under-registration in rural areas lowers Q1: read it as a floor", "Level too low: SINADEF misses deaths",
      "Too high for the same reason; the model gives 21.5 years at 60",
      "HALE only: no quality-of-life norms chosen; one national disability profile for all quintiles",
      "17% of 2025 deaths have no valid ICD-10 code",
      "Q1 has no dialysis unit, so its p_krt is 0 by construction; see the version by department",
      "Haemodialysis only", "Private clinics, 2022: first record after three months without one",
      "National only, from FISSAL's published totals for 2025",
      "Q1 has no dialysis unit, so its p_krt is 0 by construction; see the version by department",
      "Private clinics, 2022; month 12 is extrapolated; upper bound of mortality", "Haemodialysis only",
      "Public hospitals, 2025; 38% of adults have no stage recorded"
    )
  )
  rows_by_id <- all[, .(rows = .N), by = id]
  status <- status[index, on = "id"][rows_by_id, on = "id", rows := i.rows]
  status[is.na(rows), `:=`(rows = 0L, status = "Pending")]
  status_table <- status[, .(ID = id, Output = output, `Model input` = input, Priority = priority, Status = status, Note = note, Rows = rows)]

  national <- all[id %in% c("P1", "P2", "R2", "D2", "D4", "F3") & quintile == "All" & !sensitivity][order(pos, name)]
  deaths <- all[id == "D1"][, `:=`(departamento = sub(" [0-9]{4}$", "", subgroup), anio = sub(".* ", "", subgroup))]
  deaths_table <- if (nrow(deaths) == 0) NULL else {
    d <- dcast(deaths, departamento ~ name + anio, value.var = "cell", fun.aggregate = \(x) x[1], fill = dash)
    setnames(d, names(d), sub("^capture_vs_reniec_", "Capture ", sub("^deaths_registered_", "Deaths ", sub("^departamento$", "Department", names(d)))))
    d
  }
  methods <- unique(all[order(pos, name), .(ID = id, Name = name, Method = method)])

  tables <- c(
    latex(status_table, "Status of the 24 outputs (transplant outputs are out of scope)",
      "Pending: no rows yet. Rows: lines in results.csv.", c(Output = "6cm", `Model input` = "3cm", Note = "7cm")),
    latex(wide(all[(id %in% by_quintile | name %in% ends) & !sensitivity & !personal]),
      "Model inputs by district poverty quintile (Q1 = poorest)",
      "FISSAL outputs use the quintile of the facility's district as a proxy for the patient's; no dialysis unit is in a Q1 district. Rows by sex and age are in results.csv.",
      narrow),
    latex(national[, .(ID = id, Name = name, System = system, Subgroup = subgroup, Years = years, Unit = unit, Value = cell, n = num(n, "count"))],
      "National parameters"),
    latex(wide(all[id %in% c("D5", "D6") & !sensitivity]), "Life expectancy and health-adjusted life expectancy, by quintile and sex",
      "SINADEF misses deaths, so life expectancy is too high.", narrow),
    latex(deaths_table, "SINADEF deaths by department of residence and year",
      "Capture: SINADEF deaths of the year over the deaths RENIEC registered in 2023 (INEI)."),
    latex(wide(all[id == "Gap" & !name %in% ends & !sensitivity]), "EsSalud outpatient lab data, by quintile of the patient's district",
      "The patient's district is the one of the first-level facility with most of their tests.", narrow),
    latex(wide(all[sensitivity]), "Sensitivity analyses", widths = narrow),
    latex(methods, "Methods", widths = c(Method = "20cm"))
  )
  packages <- c(
    "booktabs", "longtable", "array", "multirow", "wrapfig", "float", "colortbl", "pdflscape", "tabu",
    "threeparttable", "threeparttablex", "makecell", "xcolor"
  )
  tex <- c(
    "\\documentclass[9pt]{extarticle}", "\\usepackage[a4paper,landscape,margin=1cm]{geometry}",
    sprintf("\\usepackage{%s}", packages), "\\setlength{\\tabcolsep}{3pt}", "\\begin{document}",
    "\\section*{Statistician outputs: poverty map, census, SINADEF and FISSAL}",
    paste(
      "Inputs of the distributional cost-effectiveness analysis of CKD screening and SGLT2 inhibitors in Peru.",
      "Quintile: poverty quintile of the district (INEI's 2018 map), Q1 the poorest.",
      "Cells: estimate (95\\% interval). <10: fewer than 10 people, suppressed. A dash: no number.",
      sprintf("Built %s.", format(Sys.Date()))
    ),
    tables, "\\end{document}"
  )
  dir <- tempfile("results")
  dir.create(dir)
  writeLines(tex, file.path(dir, "results.tex"), useBytes = TRUE)
  owd <- setwd(dir)
  pdf <- tryCatch(tinytex::xelatex("results.tex"), finally = setwd(owd))
  file.copy(file.path(dir, basename(pdf)), out_pdf, overwrite = TRUE)
  c(out_csv, out_pdf)
}
