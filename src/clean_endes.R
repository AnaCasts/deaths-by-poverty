# ENDES 2025 microdata (INEI) has user rights: never print rows or save them outside data/

# One row per person aged 15 and over interviewed with the health questionnaire.
# People aged 15 to 17 stay because the survey design needs the whole sample
clean_endes <- \(csalud01_csv, rech0_csv, rech4_csv, rech23_csv, out_file, linkage_file) {
  health <- c(
    "qsnumero", "qhcluster", "qssexo", "qs23", "peso15_amas", "qs26", "qs100", "qs102", "qs104",
    "qs105", "qs106", "qs107", "qs108", "qs109", "qs111", "qs112", "qs113",
    "qs900", "qs901", "qs902", "qs903s", "qs903d", "qs905s", "qs905d"
  )
  household <- c("hv001", "hv022", "hv025", "hv270", "idxh4", "sh11a", "sh11c")
  csv <- list(csalud01 = csalud01_csv, rech0 = rech0_csv, rech4 = rech4_csv, rech23 = rech23_csv)
  tabs <- map(csv, \(file) {
    tab <- fread(file, encoding = "Latin-1", keepLeadingZeros = TRUE)
    setnames(tab, tolower)
    cols <- intersect(c(health, household), names(tab))
    tab[, (cols) := map(.SD, as.numeric), .SDcols = cols]
    tab[, hhid := sub("^0+", "", trimws(hhid))] # same key if a file pads it or loses its zeros
  })
  tabs$rech0[, ubigeo := sprintf("%06d", as.integer(ubigeo))]
  stopifnot(
    !anyDuplicated(tabs$rech0, by = "hhid"),
    !anyDuplicated(tabs$rech23, by = "hhid"),
    !anyDuplicated(tabs$rech4, by = c("hhid", "idxh4"))
  )

  used <- c("hhid", "qs27", health)
  endes <- tabs$csalud01[peso15_amas > 0, ..used] # only interviewed people have a weight
  endes <- merge(endes, tabs$rech0[, .(hhid, ubigeo, hv001, hv022, hv025)], by = "hhid", all.x = TRUE)
  endes <- merge(endes, tabs$rech23[, .(hhid, hv270)], by = "hhid", all.x = TRUE)
  endes <- merge(
    endes, tabs$rech4[, .(hhid, qsnumero = idxh4, sh11a, sh11c)],
    by = c("hhid", "qsnumero"), all.x = TRUE
  )

  # The form skips QS26 and QS27 for women interviewed with the individual questionnaire, but the
  # published file has them filled. RECH4 is only a check: in 2025 it copies QS27
  endes[, `:=`(sis = qs27 %like% "A", essalud = qs27 %like% "B")] # QS27 can hold several letters

  # The monitor shows 0 to 299 mmHg, so missing codes such as 999 drop out
  readings <- c("qs903s", "qs903d", "qs905s", "qs905d")
  endes[, (readings) := map(.SD, \(x) fifelse(between(x, 1, 299), x, NA)), .SDcols = readings]
  endes[, `:=`(pas = (qs903s + qs905s) / 2, pad = (qs903d + qs905d) / 2)]
  endes[, pa_alta := pmax(pas - 140, pad - 90) >= 0] # NA if either mean is missing

  # INEI accepts a BMI of 12 to 60 (HA40 in RECH5), which also drops the code 999.9
  endes[, imc := qs900 / (qs901 / 100)^2]
  endes[!between(imc, 12, 60), imc := NA]

  # Linkage checks the request asks for. Saved before the stops below, to help explain them
  rate <- \(check, x) data.table(
    check, n = sum(x, na.rm = TRUE), of = sum(!is.na(x)), pct = round(100 * mean(x, na.rm = TRUE), 1)
  )
  adults <- endes[qs23 >= 18]
  fwrite(rbind(
    rate(
      "People in CSALUD01 with a weight (INEI reports 30,226)",
      tabs$csalud01[, fcoalesce(peso15_amas, 0) > 0]
    ),
    rate("Linked to RECH0 by HHID", !is.na(endes$hv001)),
    rate("Linked to RECH23 by HHID", !is.na(endes$hv270)),
    rate("Linked to RECH4 by HHID and QSNUMERO", !is.na(endes$sh11a)),
    rate("Adults 18 and over", endes$qs23 >= 18),
    rate("SIS: QS27 and SH11C agree, adults", adults[, sis == (sh11c == 1)]),
    rate("EsSalud: QS27 and SH11A agree, adults", adults[, essalud == (sh11a == 1)]),
    rate("Two valid blood pressure readings, adults", !is.na(adults$pa_alta)),
    rate("Valid BMI from QS900 and QS901, adults", !is.na(adults$imc)),
    rate(
      "Valid BMI, adults weighed in the household questionnaire (QS902 = 4)",
      adults[qs902 %in% 4, !is.na(imc)]
    )
  ), linkage_file)

  # HV001 and QHCLUSTER number the same clusters, so they pair one to one if the link is right
  clusters <- unique(endes[, .(hv001, qhcluster)])
  stopifnot(
    !anyNA(endes[, .(ubigeo, hv001, hv022, hv270)]),
    "QS27 is empty for an adult who reports insurance" = adults[, all(qs26 %in% 2 | qs27 %like% "[A-Z]")],
    !anyDuplicated(clusters$hv001),
    !anyDuplicated(clusters$qhcluster)
  )

  # INEI's report "Enfermedades No Transmisibles y Transmisibles, 2025", tables 1.1, 1.2, 1.3, 1.5,
  # 1.6 and 1.21, people aged 15 and over. INEI leaves out pregnant women, whom these files do not
  # show: 1% of women, so women and the checks not yet seen on real data get 2%. INEI counts as
  # treated only those whose medicines had a prescription (QS105, QS112)
  totals <- endes[, map(list(
    alta = pa_alta, hta = qs102 == 1, dm = qs109 == 1, imc = imc,
    tto_hta = fifelse(qs102 == 1, qs104 %in% 1 & qs105 %in% 1, NA),
    tto_dm = fifelse(qs109 == 1, qs111 %in% 1 & qs112 %in% 1, NA)
  ), \(x) weighted.mean(x, peso15_amas, na.rm = TRUE)), keyby = qssexo]
  men <- totals[qssexo == 1]
  women <- totals[qssexo == 2]
  # Table 1.2 by wealth quintile, both sexes. Pregnant women are 0.7% of a quintile at most
  wealth <- endes[, weighted.mean(qs102 == 1, peso15_amas, na.rm = TRUE), keyby = hv270]$V1
  stopifnot(
    all.equal(men$alta, 0.18599, tolerance = 0.01),
    all.equal(men$hta, 0.08819, tolerance = 0.01),
    all.equal(men$dm, 0.04540, tolerance = 0.01),
    all.equal(men$imc, 27.116, tolerance = 0.01),
    all.equal(men$tto_hta, 0.65550, tolerance = 0.02),
    all.equal(men$tto_dm, 0.70778, tolerance = 0.02),
    all.equal(women$alta, 0.10893, tolerance = 0.02),
    all.equal(women$hta, 0.12599, tolerance = 0.02),
    all.equal(women$dm, 0.05901, tolerance = 0.02),
    all.equal(women$imc, 28.243, tolerance = 0.02),
    all.equal(women$tto_hta, 0.61024, tolerance = 0.02),
    all.equal(women$tto_dm, 0.64278, tolerance = 0.02),
    "hypertension by wealth quintile is more than 2% away from INEI's table 1.2" = length(wealth) == 5 &&
      all(abs(wealth / c(0.08389, 0.08565, 0.09850, 0.11259, 0.15964) - 1) < 0.02)
  )

  write_parquet(endes, out_file)
  c(out_file, linkage_file)
}
