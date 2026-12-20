# Installing missing packages (nanoparquet because data.table cannot write parquet)
packages <- c("data.table", "readxl", "nanoparquet")
missing <- packages[!purrr::map_lgl(packages, requireNamespace, quietly = TRUE)]
if (length(missing) > 0) {
  install.packages(missing, repos = "https://cloud.r-project.org")
}
purrr::walk(packages, library, character.only = TRUE)

here::i_am("src/import_census_2025.R")

out_dir <- here::here("data/parquet")
dir.create(out_dir, showWarnings = FALSE)

# Census 2025: district tables exported from https://redatamcpv2025.inei.gob.pe
# Each file stacks one block of rows per district, then a national one (RESUMEN)
purrr::iwalk(c(byarea = "area", bysex = "sexo", byage = "edad"), \(variable, file) {
  raw <- as.data.table(read_excel(
    here::here("data", "census-2025", paste0(file, ".xlsX")),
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
  write_parquet(tab, file.path(out_dir, paste0("census_2025_", file, ".parquet")))
})
