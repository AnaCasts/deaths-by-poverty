# ENAHO 2025 microdata (INEI) has user rights: never print rows or save them outside data/
enaho_cleaning <- \(people_csv, dwelling_csv, sumaria_8g_csv, sumaria_12g_csv, out_file) {
  household <- c("conglome", "vivienda", "hogar")
  # Widths from Diccionario_2025.pdf, to restore any leading zero lost in the CSV
  id_width <- c(conglome = 6, vivienda = 3, hogar = 2, codperso = 2, ubigeo = 6)

  csv <- list(
    people = people_csv,
    sumaria_8g = sumaria_8g_csv,
    sumaria_12g = sumaria_12g_csv,
    dwelling = dwelling_csv
  )
  tabs <- lapply(csv, \(file) {
    tab <- fread(
      file,
      encoding = "Latin-1",
      keepLeadingZeros = TRUE,
      integer64 = "character" # p201p has 17 digits, too many for a double
    )
    setnames(tab, gsub("$", "_", tolower(names(tab)), fixed = TRUE)) # same rename INEI uses in Stata
    for (id in intersect(names(id_width), names(tab))) {
      set(tab, j = id, value = sprintf("%0*d", id_width[[id]], as.integer(tab[[id]])))
    }
    tab
  })

  # Both Sumaria files reuse gru* names for different spending:
  # gru71hd is leisure in the 8 groups and transport in the 12 groups
  setnames(tabs$sumaria_12g, \(x) sub("^(gru.*)", "\\1_12g", x))

  # No household with spending data may be lost when starting from people
  stopifnot(nrow(tabs$sumaria_8g[!tabs$people, on = household]) == 0)

  # One row per person. Each household table adds only the columns not joined yet
  enaho <- tabs$people
  for (hh in tabs[c("sumaria_8g", "sumaria_12g", "dwelling")]) {
    stopifnot(!anyDuplicated(hh, by = household))
    new <- c(household, setdiff(names(hh), names(enaho)))
    enaho <- merge(enaho, hh[, ..new], by = household, all.x = TRUE)
  }

  write_parquet(enaho, out_file)
  out_file
}
