# Step 7 of the analysis request, output 7e: deaths with chronic kidney disease (CKD) on any cause
# line, by year, insurance, sex and five-year age group, from the parquet of death_cleaning().
# Counts only, because rates wait for a population by insurance. Every margin is a "Todos" row, so
# anio "Todos" pools the years. Unknown values are "Sin dato", and a missing row means 0 deaths
death_process <- \(deaths_file, out_file) {
  ckd <- as.data.table(read_parquet(deaths_file))[erc == TRUE]
  ckd[, `:=`(
    anio = as.character(anio),
    grupo_edad = as.character(cut(
      edad, c(seq(0, 85, 5), Inf), right = FALSE,
      labels = c(sprintf("%02d-%02d", seq(0, 80, 5), seq(4, 84, 5)), "85+")
    ))
  )]
  dims <- c("anio", "seguro", "sexo", "grupo_edad")
  # cube() marks its margins with NA, so a missing value must become "Sin dato" first
  ckd[, (dims) := map(.SD, \(x) fcoalesce(x, "Sin dato")), .SDcols = dims]
  tab <- cube(ckd, j = .(muertes = .N), by = dims)
  tab[, (dims) := map(.SD, \(x) fcoalesce(x, "Todos")), .SDcols = dims]
  tab[muertes < 10, muertes := NA] # cells of 1 to 9 deaths, suppressed as the request asks
  setorderv(tab, dims)
  fwrite(tab, out_file)
  out_file
}
