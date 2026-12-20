# Check 4 of Step 5: district, department and poverty quintile of each FISSAL facility (RENAES).
# The district comes from FISSAL's own UBIGEO until SUSALUD's RENIPRESS register is on hand, so
# there is no level of care yet. Comparing district names with the lookup shows whether FISSAL
# codes are INEI's: RENIEC codes would join but name other districts
fissal_facilities <- \(services_file, quintile_file, out_file, checks_file) {
  services <- as.data.table(read_parquet(services_file))[, .(renaes, ubigeo, distrito)]
  lookup <- as.data.table(read_parquet(quintile_file))[, .(ubigeo, departamento, distrito, quintil)]

  # The most frequent UBIGEO of each RENAES (ties: the lowest code), then its most frequent name
  fac <- services[, .N, by = .(renaes, ubigeo)][order(renaes, -N, ubigeo), .SD[1], by = renaes]
  named <- services[fac[, .(renaes, ubigeo)], on = .(renaes, ubigeo)][
    , .N, by = .(renaes, distrito)][order(renaes, -N, distrito), .SD[1], by = renaes]
  fac[named, on = "renaes", distrito := i.distrito]
  # Department from the first two digits, so districts created after 2017 still get one
  depts <- lookup[, .(departamento = departamento[1]), by = .(dd = substr(ubigeo, 1, 2))]
  fac[, dd := substr(ubigeo, 1, 2)]
  fac[depts, on = "dd", departamento := i.departamento]
  fac[lookup, on = "ubigeo", `:=`(quintil = i.quintil, nombre_lookup = i.distrito)]

  in_lookup <- fac$ubigeo %in% lookup$ubigeo
  plain <- \(x) gsub(" +", " ", trimws(chartr("ÁÉÍÓÚÜÑ", "AEIOUUN", toupper(x))))
  per_row <- fac[services[, .(renaes)], on = "renaes"]
  fwrite(rbind(
    rate("FISSAL facilities (RENAES)", rep(TRUE, nrow(fac))),
    rate("Facilities with more than one UBIGEO in FISSAL", services[, uniqueN(ubigeo) > 1, by = renaes]$V1),
    rate("Facilities whose UBIGEO is in the quintile lookup", in_lookup),
    rate("Services rows at a facility with a quintile", !is.na(per_row$quintil)),
    rate(
      "FISSAL DISTRITO equals the lookup name of its UBIGEO",
      fifelse(in_lookup, plain(fac$distrito) == plain(fac$nombre_lookup), NA)
    )
  ), checks_file)

  write_parquet(fac[, .(renaes, ubigeo, distrito, departamento, quintil)], out_file)
  c(out_file, checks_file)
}
