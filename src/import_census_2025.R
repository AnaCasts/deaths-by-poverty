# Census 2025: district tables exported from https://redatamcpv2025.inei.gob.pe
# Each file stacks one block of rows per district, then a national one (RESUMEN)
import_census_2025 <- \(xlsx, variable, out_file) {
  raw <- as.data.table(readxl::read_excel(
    xlsx,
    col_names = c("note", "label", "casos", "pct", "cum_pct"),
    col_types = "text"
  ))
  raw[, block := cumsum(label %like% "^(AREA # |RESUMEN)")]
  raw[, `:=`(ubigeo = sub("AREA # ", "", label[1]), distrito = casos[1]), by = block]

  tab <- raw[!is.na(pct) & casos != "Casos", .(
    ubigeo,
    distrito,
    category = gsub(" +", " ", label),
    casos = as.integer(casos)
  )]
  national <- tab[ubigeo == "RESUMEN" & category == "Total", casos]
  tab <- tab[ubigeo != "RESUMEN" & category != "Total"]
  stopifnot(identical(sum(tab$casos), national))

  setnames(tab, "category", variable)
  write_parquet(tab, out_file)
  out_file
}
