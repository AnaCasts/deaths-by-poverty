# SUSALUD's facility register (RENIPRESS, open data): district, level of care and poverty quintile of
# every facility, keyed by its code without leading zeros (FISSAL's RENAES). UBIGEO uses INEI's codes.
# A district created after 2017 takes its district of origin's quintile, and a code that is in neither
# table (an old one, such as 160109 for Putumayo) is looked up by department and district name
renipress <- \(renipress_csv, quintile_file, new_districts_csv, out_file) {
  columns <- c("INSTITUCION", "COD_IPRESS", "NOMBRE", "CLASIFICACION", "CATEGORIA", "ESTADO", "UBIGEO", "DEPARTAMENTO", "PROVINCIA", "DISTRITO")
  header <- sub("^\ufeff", "", names(fread(renipress_csv, sep = ";", nrows = 0, encoding = "UTF-8")))
  missing <- setdiff(columns, header)
  if (length(missing) > 0) stop(basename(renipress_csv), " lacks the columns: ", toString(missing))
  reg <- withCallingHandlers(
    fread(renipress_csv, sep = ";", colClasses = "character", encoding = "UTF-8", fill = TRUE, showProgress = FALSE),
    warning = \(w) {
      if (startsWith(conditionMessage(w), "Stopped early")) stop("fread stopped early on ", basename(renipress_csv), call. = FALSE)
      invokeRestart("muffleWarning")
    }
  )
  setnames(reg, sub("^\ufeff", "", names(reg)))
  reg <- reg[, ..columns]
  reg[, renaes := sub("^0+", "", trimws(COD_IPRESS))]
  if (anyDuplicated(reg$renaes)) stop("RENIPRESS repeats facility codes: ", toString(head(reg[duplicated(renaes), renaes])))

  lookup <- as.data.table(read_parquet(quintile_file))[, .(ubigeo, quintil, departamento, distrito)]
  nd <- fread(new_districts_csv, colClasses = "character", encoding = "UTF-8")
  quintiles <- rbind(lookup[, .(ubigeo, quintil)], lookup[nd, on = c(ubigeo = "ubigeo_origen"), .(ubigeo = i.ubigeo, quintil = x.quintil)])
  by_name <- lookup[, .(dep = plain(departamento), dist = plain(distrito), inei = ubigeo)][, if (.N == 1) .(inei), by = .(dep, dist)]
  reg[, ubigeo := sprintf("%06d", suppressWarnings(as.integer(UBIGEO)))]
  reg[, `:=`(dep = plain(DEPARTAMENTO), dist = plain(DISTRITO))]
  reg[by_name, on = c("dep", "dist"), named := i.inei]
  reg[!ubigeo %in% quintiles$ubigeo & !is.na(named), ubigeo := named]
  reg[quintiles, on = "ubigeo", quintil := i.quintil]

  out <- reg[, .(
    renaes, nombre = NOMBRE, institucion = INSTITUCION, clasificacion = CLASIFICACION, categoria = CATEGORIA,
    nivel = fifelse(CATEGORIA %like% "^I{1,3}-", sub("-.*", "", CATEGORIA), NA_character_), activo = ESTADO %in% "ACTIVO",
    ubigeo, distrito = DISTRITO, departamento = DEPARTAMENTO, dd = substr(ubigeo, 1, 2), quintil
  )]
  write_parquet(out, out_file)
  out_file
}
