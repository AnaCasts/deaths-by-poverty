# SINADEF microdata: never print rows or save them outside data/

# Poverty quintile of each death's district of residence. SINADEF codes residence with RENIEC's ubigeo,
# which shares many codes with INEI's for other districts, so the code goes through the RENIEC-INEI
# table first. No source documents the code's layout: it is taken as "92-33-DD-PP-dd-000", with
# RENIEC's code in the three groups after the first two, and the checks count the layouts found
# (digits as 9) so that a wrong guess shows without printing a row. A code that does not convert falls
# back to the department, province and district names. A district created after 2017 takes its
# district of origin's quintile. Deaths abroad, or in Peru with no district, keep no quintile. Writes
# counts by year, quintile, department, insurance, sex, age and CKD, and stops if the names disagree
# with the codes or if under 97% of deaths in Peru get a quintile
death_quintile <- \(deaths_files, ubigeo_csv, quintile_file, new_districts_csv, out_file, checks_file) {
  columns <- c(
    "anio", "sexo", "edad", "seguro", "cod_ubigeo_domicilio", "pais_domicilio", "departamento_domicilio",
    "provincia_domicilio", "distrito_domicilio", "erc"
  )
  deaths <- rbindlist(map(deaths_files, \(f) as.data.table(read_parquet(f, col_select = columns))))

  lookup <- as.data.table(read_parquet(quintile_file))[, .(ubigeo, quintil, departamento, provincia, distrito)]
  nd <- fread(new_districts_csv, colClasses = "character", encoding = "UTF-8")
  quintiles <- rbind(
    lookup[, .(ubigeo, quintil)], lookup[nd, on = c(ubigeo = "ubigeo_origen"), .(ubigeo = i.ubigeo, quintil = x.quintil)]
  )
  crosswalk <- fread(ubigeo_csv, colClasses = list(character = c("inei", "reniec")), encoding = "UTF-8")
  codes <- unique(rbind(
    crosswalk[!is.na(inei) & !is.na(reniec) & reniec != "", .(reniec, inei)],
    nd[!is.na(reniec) & reniec != "", .(reniec, inei = ubigeo)]
  ))
  if (anyDuplicated(codes$reniec)) stop("RENIEC codes with two INEI codes: ", toString(codes[duplicated(reniec), reniec]))
  # Every spelling of each INEI district: the RENIEC-INEI table's, the poverty map's and the new districts'
  names <- unique(rbind(
    crosswalk[!is.na(inei), .(inei, dep = plain(departamento), prov = plain(provincia), dist = plain(distrito))],
    lookup[, .(inei = ubigeo, dep = plain(departamento), prov = plain(provincia), dist = plain(distrito))],
    nd[, .(inei = ubigeo, dep = plain(departamento), prov = plain(provincia), dist = plain(distrito))]
  ))
  unique_names <- names[, if (uniqueN(inei) == 1) .(inei = inei[1]), by = .(dep, prov, dist)]

  deaths[, `:=`(
    dep = plain(departamento_domicilio), prov = plain(provincia_domicilio), dist = plain(distrito_domicilio),
    pattern = gsub("[0-9]", "9", fcoalesce(cod_ubigeo_domicilio, "(missing)"))
  )]
  deaths[, extranjero := dep == "EXTRANJERO" | (!is.na(pais_domicilio) & !plain(pais_domicilio) %in% c("PERU", "SINREGISTRO", ""))]
  deaths[, reniec := fifelse(
    cod_ubigeo_domicilio %like% "^[0-9]{2}-[0-9]{2}-[0-9]{2}-[0-9]{2}-[0-9]{2}",
    gsub("-", "", substr(cod_ubigeo_domicilio, 7, 14)), NA_character_
  )]
  deaths[codes, on = "reniec", by_code := fifelse(extranjero, NA_character_, i.inei)]
  deaths[unique_names, on = c("dep", "prov", "dist"), by_name := fifelse(extranjero | !is.na(by_code), NA_character_, i.inei)]
  deaths[, inei := fcoalesce(by_code, by_name)]
  deaths[, agrees := fifelse(
    is.na(by_code) | dist %in% c("", "SINREGISTRO"), NA,
    paste(by_code, dist) %chin% names[, paste(inei, dist)]
  )]
  deaths[quintiles, on = c(inei = "ubigeo"), quintil := i.quintil]
  deaths[, dd := substr(inei, 1, 2)]

  flag <- \(check, x, of = rep(TRUE, length(x))) {
    data.table(anio = deaths$anio, x, of)[, .(check, n = sum(x & of, na.rm = TRUE), of = sum(of & !is.na(x))), keyby = anio]
  }
  peru <- !deaths$extranjero
  checks <- rbind(
    flag("Matched by code", !is.na(deaths$by_code)),
    flag("Matched by name", !is.na(deaths$by_name)),
    flag("Residence abroad", deaths$extranjero),
    flag("Residence in Peru with no district", peru & is.na(deaths$inei)),
    flag("Deaths with a quintile, of deaths in Peru", !is.na(deaths$quintil), peru),
    flag("District name agrees with the code", deaths$agrees),
    deaths[, .(n = .N), keyby = .(anio, pattern)][, of := sum(n), by = anio][, .(anio, check = paste("Code pattern:", pattern), n, of)]
  )
  checks[, pct := round(100 * n / of, 1)]
  stops <- checks[
    (check == "District name agrees with the code" & of > 0 & pct < 95) |
      (check == "Deaths with a quintile, of deaths in Peru" & of > 0 & pct < 97)
  ]
  checks[between(n, 1, 9), `:=`(n = NA, pct = NA)]
  fwrite(checks[, .(check, anio, n, of, pct)], checks_file)
  if (nrow(stops) > 0) {
    stop(
      "SINADEF residence does not convert to INEI districts: ", paste0(stops$check, " ", stops$anio, ": ", stops$pct, "%", collapse = "; "),
      ". The RENIEC code layout or the RENIEC-INEI table is wrong; see ", basename(checks_file)
    )
  }
  write_parquet(deaths[, .(n = .N), keyby = .(anio, quintil, dd, extranjero, seguro, sexo, edad, erc)], out_file)
  c(out_file, checks_file)
}
