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
  tabs <- map(csv, \(file) {
    tab <- fread(
      file,
      encoding = "Latin-1",
      keepLeadingZeros = TRUE,
      integer64 = "character" # p201p has 17 digits, too many for a double
    )
    setnames(tab, gsub("$", "_", tolower(names(tab)), fixed = TRUE)) # same rename INEI uses in Stata
    ids <- intersect(names(id_width), names(tab))
    tab[, (ids) := map2(.SD, id_width[ids], \(x, width) sprintf("%0*d", width, as.integer(x))), .SDcols = ids]
    # fread leaves decimals as text if they have a comma, such as "123,45"
    commas <- names(tab)[map_lgl(tab, \(x) is.character(x) && any(grepl(",", x, fixed = TRUE)))]
    tab[, (commas) := map(.SD, \(x) type.convert(x, dec = ",", as.is = TRUE)), .SDcols = commas]
    # Numeric in the dictionary, but fread returns text if the CSV pads them with zeros or blanks
    numbers <- intersect(c("dominio", "estrato", "mieperho", "factor07", "gashog2d", "inghog1d"), names(tab))
    tab[, (numbers) := imap(.SD, \(x, name) tryCatch(
      as.numeric(x),
      warning = \(w) stop(name, " has text that is not a number") # instead of a silent NA
    )), .SDcols = numbers]
    tab
  })

  # Both Sumaria files reuse gru* names for different spending:
  # gru71hd is leisure in the 8 groups and transport in the 12 groups
  setnames(tabs$sumaria_12g, \(x) sub("^(gru.*)", "\\1_12g", x))

  # No household with spending data may be lost when starting from people
  stopifnot(nrow(tabs$sumaria_8g[!tabs$people, on = household]) == 0)

  # One row per person. Each household table adds only the columns not joined yet
  enaho <- reduce(tabs[c("sumaria_8g", "sumaria_12g", "dwelling")], .init = tabs$people, \(joined, hh) {
    stopifnot(!anyDuplicated(hh, by = household))
    new <- c(household, setdiff(names(hh), names(joined)))
    merge(joined, hh[, ..new], by = household, all.x = TRUE)
  })

  write_parquet(enaho, out_file)
  out_file
}
