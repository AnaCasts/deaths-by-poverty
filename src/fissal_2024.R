# FISSAL microdata is open data: still, never print rows or save them outside data/

# A check of the 2022 clinic outputs with FISSAL's 2024 file of private haemodialysis clinics (January to
# May, all ages; Latin-1, comma-separated). Its ids do not link to other files, it has no age and its
# SEXO is unusable (most patients appear as both), so it gives only patients on haemodialysis by quintile
# of the clinic's district (F1) and new starts: first record from March to May, times 12/3 (F2). The
# patient's clinic is the one with most months, ties going to the latest
fissal_2024 <- \(csv, renipress_file, out_file) {
  tab <- withCallingHandlers(
    fread(csv, sep = ",", colClasses = "character", encoding = "Latin-1", showProgress = FALSE),
    warning = \(w) {
      if (startsWith(conditionMessage(w), "Stopped early")) stop("fread stopped early on ", basename(csv), call. = FALSE)
      invokeRestart("muffleWarning")
    }
  )
  setnames(tab, toupper(trimws(names(tab))))
  year_column <- names(tab)[names(tab) %like% "^A.{1,2}O_ATENCION$"] # A\u00d1O_ATENCION, an N with a tilde
  missing <- setdiff(c("DOCUMENTO_ANONIMIZADO", "MES_ATENCION", "RENAES", "HEMODIALISIS"), names(tab))
  if (length(year_column) != 1 || length(missing) > 0) stop(basename(csv), " lacks the columns: ", toString(c(missing, if (length(year_column) != 1) "A\u00d1O_ATENCION")))

  hd <- unique(tab[HEMODIALISIS == "SI", .(
    id = DOCUMENTO_ANONIMIZADO, renaes = sub("^0+", "", trimws(RENAES)),
    mes = 12L * (as.integer(get(year_column)) - 2024L) + as.integer(MES_ATENCION)
  )])
  facilities <- as.data.table(read_parquet(renipress_file))[, .(renaes, quintil)]
  unknown <- setdiff(unique(hd$renaes), facilities$renaes)
  if (length(unknown) > 0) stop("FISSAL facilities missing from RENIPRESS: ", toString(unknown))
  home <- hd[, .(meses = .N, ultimo = max(mes)), by = .(id, renaes)][order(id, -meses, -ultimo), .SD[1], by = id]
  patients <- hd[, .(primero = min(mes)), by = id][home, on = "id", renaes := i.renaes][facilities, on = "renaes", quintil := i.quintil]

  quintiles <- c("All", paste0("Q", 1:5))
  out <- rbindlist(map(quintiles, \(q) {
    p <- if (q == "All") patients else patients[quintil %in% as.integer(sub("Q", "", q))]
    starts <- p[between(primero, 3, 5), .N]
    data.table(
      id = c("F1", "F2"), name = c("dialysis_patients", "dialysis_starts"), quintile = q,
      estimate = c(nrow(p), starts * 12 / 3), n = c(nrow(p), starts)
    )
  }))[, .(
    id, name, system = "SIS", quintile, subgroup = "2024 check, private clinics, all ages", estimate, lo = NA_real_, hi = NA_real_, n,
    method = paste(
      fifelse(name == "dialysis_patients", "Patients with haemodialysis in FISSAL's private clinics from January to May 2024, all ages", "New haemodialysis starts in 2024: first record from March to May, times 12/3, all ages"),
      "(FISSAL's 2024 file, which does not link to the other years); quintile of the facility's district, used as a proxy for the patient's",
      sep = " "
    ),
    years = 2024L
  )]
  fwrite(suppress_small(out), out_file)
  out_file
}
