# FISSAL microdata is open data: still, never print rows or save them outside data/

# One row per adult patient of a FISSAL services file (from clean_fissal_services()), in `year` if
# given. The patient's facility is the one with most months of services, ties going to the latest
# month, and its district (RENIPRESS) gives the quintile, as a proxy for the patient's district.
# Age is the last one recorded; the CKD stage is the highest coded (N181 to N185 are 1 to 5, N180 is 6;
# 0 if none). Months run from 1 to 12 within `year`, and are missing without it
fissal_patients <- \(services_file, renipress_file, out_file, year = NULL) {
  columns <- c("documento_anonimizado", "renaes", "sexo", "edad", "fecha_atencion", "monto_bruto", "codigo_diagnostico", "sesiones")
  services <- as.data.table(read_parquet(services_file, col_select = columns))
  if (!is.null(year)) services <- services[year(fecha_atencion) == year]
  facilities <- as.data.table(read_parquet(renipress_file))[, .(renaes, quintil, dd, departamento)]
  unknown <- setdiff(unique(services$renaes), facilities$renaes)
  if (length(unknown) > 0) stop("FISSAL facilities missing from RENIPRESS: ", toString(unknown))

  services[, mes := 12L * year(fecha_atencion) + month(fecha_atencion)]
  home <- unique(services[, .(documento_anonimizado, renaes, mes)])[
    , .(meses = .N, ultimo = max(mes)), by = .(documento_anonimizado, renaes)
  ][order(documento_anonimizado, -meses, -ultimo), .SD[1], by = documento_anonimizado]
  stages <- c(N181 = 1L, N182 = 2L, N183 = 3L, N184 = 4L, N185 = 5L, N180 = 6L)
  patients <- services[order(fecha_atencion), .(
    sexo = names(which.max(table(sexo))),
    edad = last(c(NA_integer_, edad[!is.na(edad)])),
    primero = min(mes), ultimo = max(mes), n_meses = uniqueN(mes), meses_sesion = uniqueN(mes[sesiones > 0]),
    sesiones = sum(sesiones), monto = sum(monto_bruto),
    estadio = max(0L, stages[codigo_diagnostico], na.rm = TRUE)
  ), by = .(id = documento_anonimizado)]
  patients[home, on = c(id = "documento_anonimizado"), renaes := i.renaes]
  patients[facilities, on = "renaes", `:=`(quintil = i.quintil, dd = i.dd, departamento = i.departamento)]
  start <- if (is.null(year)) NA_integer_ else 12L * as.integer(year)
  out <- patients[edad >= 18, .(
    id, sexo, edad, quintil, dd, departamento, primer_mes = primero - start, ultimo_mes = ultimo - start,
    n_meses, meses_sesion, sesiones, monto, estadio
  )]
  write_parquet(out, out_file)
  out_file
}
