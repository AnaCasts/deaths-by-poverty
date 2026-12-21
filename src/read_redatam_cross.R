# One cross-tab exported from INEI's 2025 census portal (https://redatamcpv2025.inei.gob.pe): a row
# variable by sex, inside each insurance group, in blocks per district ("AREA # <ubigeo>"). Returns one
# row per district, insurance label and row label, with men and women. Totals, headers and the
# national summary (RESUMEN) are left out, and a cell with no number is 0
read_redatam_cross <- \(xlsx) {
  raw <- as.data.table(readxl::read_excel(xlsx, col_names = FALSE, col_types = "text", .name_repair = "minimal"))
  setnames(raw, paste0("v", seq_along(raw)))
  summary <- which(fcoalesce(raw$v1, raw$v2, raw$v3) %like% "^RESUMEN")
  if (length(summary) > 0) raw <- raw[seq_len(summary[1] - 1)]

  # Districts open with "AREA # <ubigeo>" and insurance groups with the sex header (Hombre, Mujer)
  last <- \(start) nafill(fifelse(start, seq_along(start), NA_integer_), "locf")
  raw[, ubigeo := sub("^AREA # *", "", v2)[last(v2 %like% "^AREA #")]]
  raw[, control := v2[last(!is.na(v2) & v4 %in% "Hombre")]]
  number <- \(x) fcoalesce(suppressWarnings(as.numeric(gsub("[^0-9]", "", x))), 0)
  # Each district also has a "Total" block of all insurance groups together, left out like the rows
  raw[is.na(v2) & !is.na(v3) & !v3 %like% "^Total" & !is.na(control) & !control %like% "^Total", .(
    ubigeo, control, fila = gsub(" +", " ", v3), hombres = number(v4), mujeres = number(v5)
  )]
}
