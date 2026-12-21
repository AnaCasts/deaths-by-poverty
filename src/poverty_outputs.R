# Outputs P1 to P4 of the statistician's sheet, from the district quintile lookup. Writes `lookup_csv`,
# the 2025 census districts with their 2018 poverty (INEI's point estimate, published by CEPLAN and
# copied in `ubigeo_csv`, which INEI's PDF does not print), its 95% interval, quintile and adults. A
# district created after 2017 takes its district of origin's values. P4 cuts quintiles again on the
# interval's lower and upper bounds and counts the districts that change. `n` is the adults of 2025
# behind each number
poverty_outputs <- \(quintile_file, ubigeo_csv, new_districts_csv, cross_file, lookup_csv, out_file) {
  map_tab <- as.data.table(read_parquet(quintile_file))
  points <- fread(ubigeo_csv, colClasses = list(character = c("inei", "reniec")), encoding = "UTF-8")
  map_tab[points, on = c(ubigeo = "inei"), pobreza := i.pct_pobreza_total]
  off <- map_tab[is.na(pobreza) | pobreza < ic_inferior - 0.05 | pobreza > ic_superior + 0.05, ubigeo]
  if (length(off) > 0) stop("poverty point estimates missing or outside INEI's 95% interval: ", toString(off))

  nd <- fread(new_districts_csv, colClasses = "character", encoding = "UTF-8")
  cols <- c("ubigeo", "departamento", "provincia", "distrito", "pobreza", "ic_inferior", "ic_superior", "quintil", "adultos_2017")
  lookup <- rbind(
    map_tab[, ..cols][, `:=`(nuevo = FALSE, ubigeo_origen = NA_character_)],
    map_tab[nd, on = c(ubigeo = "ubigeo_origen"), .(
      ubigeo = i.ubigeo, departamento = i.departamento, provincia = i.provincia, distrito = i.distrito, pobreza,
      ic_inferior, ic_superior, quintil, adultos_2017 = NA_integer_, nuevo = TRUE, ubigeo_origen = x.ubigeo
    )]
  )
  adults <- as.data.table(read_parquet(cross_file))[edad_min >= 18, .(adultos = sum(personas)), by = ubigeo]
  lookup[adults, on = "ubigeo", adultos_2025 := i.adultos]
  setcolorder(lookup, c(cols, "adultos_2025", "nuevo", "ubigeo_origen"))
  fwrite(lookup[order(ubigeo)], lookup_csv)

  # One row per quintile and the total
  by_quintile <- \(tab, j) {
    rbind(tab[, eval(j), keyby = .(quintile = paste0("Q", quintil))], tab[, eval(j)][, quintile := "All"], fill = TRUE)
  }
  rows <- \(id, name, tab, j, method, years = "2018", subgroup = "All") {
    grid <- data.table(quintile = c("All", paste0("Q", 1:5)))
    out <- merge(grid, by_quintile(tab, j), by = "quintile", all.x = TRUE)
    out[, .(id, name, system = "Both", quintile, subgroup, estimate, lo = NA_real_, hi = NA_real_, n = fcoalesce(as.numeric(n), 0), method, years)]
  }
  mapped <- lookup[nuevo == FALSE]
  # P4: the ranking on each bound of the interval, poorest first, ties broken by INEI's ranking
  changed <- \(bound) {
    ranked <- map_tab[order(-get(bound), ubicacion)][, nuevo_quintil := cut_quintile(adultos_2017)]
    lookup[ranked, on = "ubigeo", nomatch = NULL][nuevo_quintil != quintil]
  }
  out <- rbind(
    rows("P1", "districts_with_quintile", lookup, quote(.(estimate = as.numeric(.N), n = sum(adultos_2025))),
      "2025 census districts with a poverty quintile: INEI's 2018 map, quintiles of 2017 census adults, plus districts created later with their district of origin's quintile; n is their adults in 2025; lookup in district_quintile.csv"),
    rows("P2", "new_districts", lookup[nuevo == TRUE], quote(.(estimate = as.numeric(.N), n = sum(adultos_2025))),
      "Districts created after the 2017 census, by the quintile of their district of origin (the district of the same province that lost population between the censuses); n is their adults in 2025"),
    rows("P3", "districts", mapped, quote(.(estimate = as.numeric(.N), n = sum(adultos_2025))), "Districts of INEI's 2018 poverty map"),
    rows("P3", "adults", lookup, quote(.(estimate = as.numeric(sum(adultos_2025)), n = sum(adultos_2025))),
      "Adults 18 and over in the 2025 census; districts created later in their origin's quintile", years = "2025"),
    rows("P3", "poverty_min", mapped, quote(.(estimate = min(pobreza), n = sum(adultos_2025))), "Lowest monetary poverty of a district, % (INEI's 2018 map)"),
    rows("P3", "poverty_max", mapped, quote(.(estimate = max(pobreza), n = sum(adultos_2025))), "Highest monetary poverty of a district, % (INEI's 2018 map)"),
    rows("P3", "share_lima_metro", lookup, quote(.(estimate = sum(adultos_2025[substr(ubigeo, 1, 4) == "1501"]) / sum(adultos_2025), n = sum(adultos_2025))),
      "Share of the quintile's adults (2025 census) living in the province of Lima (Lima Metropolitana)", years = "2025"),
    rows("P4", "districts_changed", changed("ic_inferior"), quote(.(estimate = as.numeric(.N), n = sum(adultos_2025))),
      "Districts that change quintile when the 95% interval's lower bound replaces the point ranking; quintiles cut again on 2017 adults; the quintile is the original one; n is their adults in 2025",
      subgroup = "Lower bound"),
    rows("P4", "districts_changed", changed("ic_superior"), quote(.(estimate = as.numeric(.N), n = sum(adultos_2025))),
      "Districts that change quintile when the 95% interval's upper bound replaces the point ranking; quintiles cut again on 2017 adults; the quintile is the original one; n is their adults in 2025",
      subgroup = "Upper bound")
  )
  # A quintile with no such district counts 0
  out[is.na(estimate) & name %in% c("districts_with_quintile", "new_districts", "districts", "districts_changed"), estimate := 0]
  fwrite(suppress_small(out), out_file)
  c(lookup_csv, out_file)
}
