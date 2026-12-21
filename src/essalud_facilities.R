# Level of care and poverty quintile of each facility of the EsSalud lab file, which gives only its name
# (IPRESS) and district. Candidates are RENIPRESS's EsSalud facilities of the same district, active ones
# first: a single candidate is taken ("only one"); among several, the closest name, if its edit distance
# is at most 0.4 of the longer name ("name"). Otherwise the facility stays unmatched and its level comes
# from its name: II for hospitals and institutes (HOSPITAL, INSTITUTO, "H."), I for the rest ("words");
# so does a matched facility whose register category has no level. The quintile is the district's
# (from any facility of the register there), so new districts get their district of origin's quintile
essalud_facilities <- \(labs_file, renipress_file, out_file, checks_file) {
  sites <- as.data.table(read_parquet(labs_file, col_select = c("ipress", "ubigeo")))[, .(registros = .N), keyby = .(ubigeo, ipress)]
  register <- as.data.table(read_parquet(renipress_file))
  essalud <- register[institucion == "ESSALUD"]
  districts <- register[!is.na(quintil), .(quintil = quintil[1], dd = dd[1]), by = ubigeo]
  by_words <- \(name) fifelse(plain(name) %like% "HOSPITAL|INSTITUTO" | toupper(trimws(name)) %like% "^H\\.", "II", "I")

  matched <- rbindlist(pmap(sites[, .(ipress, ubigeo)], \(ipress, ubigeo) {
    rows <- which(essalud$ubigeo == ubigeo) # outside the brackets, where `ubigeo` would be the column
    here <- essalud[rows]
    candidates <- if (any(here$activo)) here[activo == TRUE] else here
    if (nrow(candidates) == 1) return(data.table(renaes = candidates$renaes, nivel = candidates$nivel, metodo = "only one"))
    if (nrow(candidates) > 1) {
      a <- plain(ipress)
      b <- plain(candidates$nombre)
      distance <- drop(utils::adist(a, b)) / pmax(nchar(a), nchar(b))
      best <- which.min(distance)
      if (distance[best] <= 0.4) return(data.table(renaes = candidates$renaes[best], nivel = candidates$nivel[best], metodo = "name"))
    }
    data.table(renaes = NA_character_, nivel = NA_character_, metodo = "words")
  }))
  out <- cbind(sites[, .(ipress, ubigeo, registros)], matched)
  out[, nivel := fcoalesce(nivel, by_words(ipress))]
  out[districts, on = "ubigeo", `:=`(quintil = i.quintil, dd = i.dd)]

  share <- \(check, x, weight = rep(1, length(x))) data.table(check, valor = NA_character_, n = sum(weight[x]), of = sum(weight))
  checks <- rbind(
    share("EsSalud facilities (IPRESS and district) in the lab file", rep(TRUE, nrow(out))),
    share("Matched to RENIPRESS, the only EsSalud facility of the district", out$metodo == "only one"),
    share("Matched to RENIPRESS by name", out$metodo == "name"),
    share("Not matched: level from the name", out$metodo == "words"),
    share("Records at matched facilities", out$metodo != "words", out$registros),
    share("Facilities with a quintile", !is.na(out$quintil)),
    out[metodo == "words", .(check = "Not matched", valor = paste(ipress, ubigeo, nivel, sep = " / "), n = registros, of = NA_real_)]
  )
  checks[, pct := round(100 * n / of, 1)]
  fwrite(checks, checks_file)
  write_parquet(out[, .(ipress, ubigeo, renaes, nivel, quintil, dd, metodo)], out_file)
  c(out_file, checks_file)
}
