# Outputs R1 to R5 of the statistician's sheet: adults of the 2025 census by poverty quintile of their
# district, insurance, sex and age, in the request's long format. Also writes `population_file`, the
# whole population by quintile, insurance, sex and age group, the denominator of every rate. A district
# created after 2017 takes its district of origin's quintile. Insurance groups: SIS (alone or with
# another, except EsSalud: nobody has both in 2025), EsSalud, Other and None
census_outputs <- \(cross_file, residence_file, quintile_file, new_districts_csv, population_file, out_file) {
  lookup <- as.data.table(read_parquet(quintile_file))[, .(ubigeo, quintil)]
  nd <- fread(new_districts_csv, colClasses = "character", encoding = "UTF-8")
  lookup <- rbind(lookup, lookup[nd, on = c(ubigeo = "ubigeo_origen"), .(ubigeo = i.ubigeo, quintil = x.quintil)])
  read_with_quintile <- \(file) {
    tab <- as.data.table(read_parquet(file))
    tab[lookup, on = "ubigeo", quintil := i.quintil]
    if (anyNA(tab$quintil)) stop("2025 census districts with no quintile: ", toString(unique(tab[is.na(quintil), ubigeo])))
    tab[, system := c(EsSalud = "EsSalud", SIS = "SIS", Otro = "Other", Ninguno = "None")[seguro]]
  }
  cross <- read_with_quintile(cross_file)
  write_parquet(cross[, .(personas = sum(personas)), keyby = .(quintil, seguro, sexo, edad_min)], population_file)

  # People in every combination of quintile, system and the `by` column, margins included (quintile
  # "All", system "Both", subgroup "All"). A combination with nobody is a 0
  systems <- c("EsSalud", "SIS", "Other", "None")
  tally <- \(tab, by = NULL) {
    sums <- cube(tab, j = .(n = sum(personas)), by = c("quintil", "system", by))
    sums[, `:=`(
      quintile = fifelse(is.na(quintil), "All", paste0("Q", quintil)), system = fcoalesce(system, "Both"),
      subgroup = if (is.null(by)) "All" else fcoalesce(get(by), "All")
    )]
    grid <- CJ(quintile = c("All", paste0("Q", 1:5)), system = c(systems, "Both"), subgroup = unique(c("All", sums$subgroup)))
    out <- merge(grid, sums[, .(quintile, system, subgroup, n)], by = c("quintile", "system", "subgroup"), all.x = TRUE)
    out[is.na(n), n := 0]
  }

  adults <- cross[edad_min >= 18]
  adults[, `:=`(
    sex = fifelse(sexo == "Hombre", "Men", "Women"),
    band = fcase(edad_min == 18, "18-19", edad_min == 85, "85+", default = paste0(edad_min, "-", edad_min + 4))
  )]
  adults[, group := paste(sex, band)]
  total <- tally(adults)
  everyone <- total[quintile == "All", .(system, all = n)]
  r1 <- tally(adults, "group")[, `:=`(id = "R1", name = "adults", estimate = n)]
  r2 <- total[quintile == "All" & system %in% c("Both", "EsSalud", "SIS")]
  r2[, `:=`(
    id = "R2", name = c(Both = "adults_total", EsSalud = "share_essalud", SIS = "share_sis")[system],
    estimate = fifelse(system == "Both", n, n / everyone[system == "Both", all])
  )]
  r3 <- total[quintile != "All" & system %in% c("EsSalud", "SIS")][everyone, on = "system", nomatch = NULL]
  r3[, `:=`(id = "R3", name = "popshare", estimate = n / all)]
  r4 <- tally(adults[edad_min >= 60], "sex")[, `:=`(id = "R4", name = "adults_60plus", estimate = n)]
  residence <- read_with_quintile(residence_file)
  moved <- tally(residence[residencia %like% "^En otro distrito"])
  r5 <- tally(residence)[system %in% c("EsSalud", "SIS", "Both")]
  r5[moved, on = c("quintile", "system", "subgroup"), m := i.n]
  r5[, `:=`(id = "R5", name = "moved_5y", estimate = m / n)]

  base <- "2025 census (INEI's online portal), by poverty quintile of the district (INEI's 2018 map, quintiles of 2017 census adults); districts created after 2017 take their district of origin's quintile; SIS includes people with SIS and another insurer, EsSalud excludes SIS"
  methods <- c(
    R1 = "Adults 18 and over", R2 = "Adults 18 and over; shares of all adults",
    R3 = "Share of the insurer's adults 18 and over living in each quintile", R4 = "Adults 60 and over",
    R5 = "Share of adults 18 and over who lived in another district of Peru five years before (S5_P5); those who lived abroad stay in the denominator"
  )
  out <- rbindlist(list(r1, r2, r3, r4, r5), fill = TRUE)[, .(
    id, name, system, quintile, subgroup, estimate, lo = NA_real_, hi = NA_real_, n,
    method = paste0(methods[id], "; ", base), years = 2025L
  )]
  fwrite(suppress_small(out), out_file)
  c(population_file, out_file)
}
