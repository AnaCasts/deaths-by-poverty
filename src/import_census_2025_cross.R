# Census 2025 by district, insurance, sex and age, built from 104 public cross-tabs of INEI's portal:
# four queries for each of its 26 selections (see docs/superpowers/plans/2026-12-21-results-tables.md):
# all ages (todas), 18 and over (adultos), under 1 (menores1) and, for adults, where they lived five
# years before (residencia). Ages 0 and 1-4 split the portal's 0-4 group, and 15-17 and 18-19 its 15-19
# group, because death rates need infants apart and the request needs adults. Lima's codes 26 and 27
# become INEI's 15, as in the 2017 census. Stops if a district differs from the one-way tables by age
# (byage) or sex (bysex) by more than the 2 people the portal lists as "Ignorado"
import_census_2025_cross <- \(xlsx_files, byage_file, bysex_file, out_file, residence_file) {
  selections <- c(
    "Amazonas", "Ancash", "Apurimac", "Arequipa", "Ayacucho", "Cajamarca", "Callao", "Cusco", "Huancavelica",
    "Huanuco", "Ica", "Junin", "LaLibertad", "Lambayeque", "ResLima", "RegLima", "Loreto", "MadredeDios",
    "Moquegua", "Pasco", "Piura", "Puno", "SanMartin", "Tacna", "Tumbes", "Ucayali"
  )
  expected <- as.vector(outer(c("todas", "adultos", "menores1", "residencia"), selections, paste, sep = "_"))
  found <- sub("\\.xlsx$", "", basename(xlsx_files))
  missing <- setdiff(expected, found)
  if (length(missing) > 0) stop("2025 census cross-tabs missing: ", toString(missing))

  tabs <- rbindlist(map(xlsx_files[found %in% expected], \(f) {
    read_redatam_cross(f)[, consulta := sub("_.*", "", basename(f))]
  }))
  both <- unique(tabs$control[grepl("(SIS)", tabs$control, fixed = TRUE) & tabs$control %like% "EsSalud"])
  if (length(both) > 0) stop("insurance labels with both SIS and EsSalud: ", toString(both))
  tabs[, seguro := fcase(
    grepl("(SIS)", control, fixed = TRUE), "SIS",
    control %like% "EsSalud", "EsSalud",
    control %like% "^No tiene", "Ninguno",
    default = "Otro"
  )]
  lima <- \(x) fifelse(substr(x, 1, 2) %in% c("26", "27"), paste0("15", substr(x, 3, 6)), x)
  tabs[, ubigeo := lima(ubigeo)]

  ages <- tabs[consulta != "residencia"]
  ages[, edad_min := as.integer(sub("^De ([0-9]+).*", "\\1", fila))]
  if (anyNA(ages$edad_min)) stop("age labels not read: ", toString(unique(ages[is.na(edad_min), fila])))
  long <- melt(ages, measure.vars = c("hombres", "mujeres"), variable.name = "sexo", value.name = "personas")
  long[, sexo := fifelse(sexo == "hombres", "Hombre", "Mujer")]
  wide <- dcast(
    long, ubigeo + seguro + sexo + edad_min ~ consulta, value.var = "personas", fun.aggregate = sum, fill = 0
  )
  cross <- rbind(
    wide[!edad_min %in% c(0, 15), .(ubigeo, seguro, sexo, edad_min, personas = todas)],
    wide[edad_min == 0, .(ubigeo, seguro, sexo, edad_min = 0L, personas = menores1)],
    wide[edad_min == 0, .(ubigeo, seguro, sexo, edad_min = 1L, personas = todas - menores1)],
    wide[edad_min == 15, .(ubigeo, seguro, sexo, edad_min = 15L, personas = todas - adultos)],
    wide[edad_min == 15, .(ubigeo, seguro, sexo, edad_min = 18L, personas = adultos)]
  )
  cross <- cross[, .(personas = sum(personas)), keyby = .(ubigeo, seguro, sexo, edad_min)]
  if (any(cross$personas < 0)) stop(cross[personas < 0, .N], " cells are negative: a query and its filter disagree")
  adults_20 <- wide[edad_min >= 20, sum(abs(todas - adultos))]
  if (adults_20 > 0) stop("the adult query differs from the all-ages query at 20 and over by ", adults_20, " people")

  # Same totals as the one-way tables, by district and age group, and by district and sex
  byage <- as.data.table(read_parquet(byage_file))[, .(
    ubigeo = lima(ubigeo), edad_min = as.integer(sub("^De ([0-9]+).*", "\\1", edad)), casos
  )]
  mine <- cross[, .(personas = sum(personas)), by = .(ubigeo, edad_min = fcase(edad_min == 1L, 0L, edad_min == 18L, 15L, default = edad_min))]
  age_gap <- merge(mine, byage, by = c("ubigeo", "edad_min"), all = TRUE)[, sum(abs(fcoalesce(personas, 0) - fcoalesce(casos, 0L)))]
  bysex <- as.data.table(read_parquet(bysex_file))[, .(ubigeo = lima(ubigeo), sexo, casos)]
  sex_gap <- merge(cross[, .(personas = sum(personas)), by = .(ubigeo, sexo)], bysex, by = c("ubigeo", "sexo"), all = TRUE)[
    , sum(abs(fcoalesce(personas, 0) - fcoalesce(casos, 0L)))
  ]
  if (age_gap > 2 || sex_gap > 2) {
    stop("cross-tabs differ from the one-way tables by ", age_gap, " people by age and ", sex_gap, " by sex")
  }

  residence <- tabs[consulta == "residencia", .(personas = sum(hombres + mujeres)), keyby = .(ubigeo, seguro, residencia = fila)]
  if (sum(residence$personas) != cross[edad_min >= 18, sum(personas)]) {
    stop("adults by residence five years before do not add up to adults by age")
  }
  write_parquet(cross, out_file)
  write_parquet(residence, residence_file)
  c(out_file, residence_file)
}
