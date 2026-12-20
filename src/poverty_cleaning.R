# Step 3 of the analysis request: poverty quintile of each district, 1 = poorest.
# The CSV is Annex 1 of INEI's "Mapa de pobreza monetaria provincial y distrital 2018" (pp. 55-95),
# transcribed once from the PDF and checked against Annexes 2 and 4. The map publishes only the
# 95% interval and the rank (ubicacion 1 = poorest). Annex 1 skips rank 1522, 150906 PACHANGARA:
# the CSV takes it from Annex 2, and its robust group (16) from its neighbours in the ranking.
# Quintiles weigh districts by adults of the 2017 census, which the map and the death rates use
poverty_cleaning <- \(poverty_csv, census_file, out_file) {
  map <- fread(poverty_csv, colClasses = list(character = "ubigeo"), encoding = "UTF-8")
  # The 1,874 districts of the 2017 census, with INEI's population projection to June 2020
  stopifnot(
    nrow(map) == 1874,
    map$ubigeo %like% "^[0-9]{6}$",
    !anyDuplicated(map$ubigeo),
    setequal(map$ubicacion, 1:1874),
    map$ic_inferior <= map$ic_superior,
    sum(map$poblacion_2020) == 32625948
  )

  # Only district counts leave polars. C5P41 codes 116 (not applicable) and 117 (missing) are not ages
  census <- polars::pl$scan_parquet(census_file)$
    group_by("ccdd", "ccpp", "ccdi")$
    agg(personas = polars::pl$len(), adultos = polars::pl$col("c5p41")$is_between(18, 115)$sum())$
    collect()
  census <- setDT(as.data.frame(census))
  stopifnot("INEI counted 29,381,884 people in the 2017 census" = sum(census$personas) == 29381884)
  census[, ubigeo := sprintf("%02d%02d%02d", as.integer(ccdd), as.integer(ccpp), as.integer(ccdi))]

  map <- merge(map, census[, .(ubigeo, adultos_2017 = as.integer(adultos))], by = "ubigeo", all = TRUE)
  unmatched <- map[is.na(ubicacion) | is.na(adultos_2017), ubigeo]
  if (length(unmatched) > 0) stop("districts only in the map or only in the census: ", toString(unmatched))

  # Adults add up from the poorest district, which goes whole to the quintile holding its middle
  # adult. So a quintile can miss 20% of adults by at most the largest district
  setorder(map, ubicacion)
  map[, quintil := findInterval(
    (cumsum(adultos_2017) - adultos_2017 / 2) / sum(adultos_2017), c(0.2, 0.4, 0.6, 0.8)
  ) + 1L]
  shares <- map[, sum(adultos_2017), keyby = quintil]$V1 / sum(map$adultos_2017)
  stopifnot(length(shares) == 5, abs(shares - 0.2) <= max(map$adultos_2017) / sum(map$adultos_2017))

  write_parquet(map, out_file)
  out_file
}
