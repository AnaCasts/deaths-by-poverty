# Installing missing packages
packages <- c("polars", "redatam")
missing <- packages[!purrr::map_lgl(packages, requireNamespace, quietly = TRUE)]
if ("polars" %in% missing) {
  Sys.setenv(NOT_CRAN = "true") # lets polars fetch a prebuilt Rust library instead of compiling
  install.packages("polars", repos = "https://community.r-multiverse.org")
}
if ("redatam" %in% missing) {
  install.packages("redatam", repos = "https://cloud.r-project.org")
}
purrr::walk(packages, library, character.only = TRUE)

here::i_am("src/import_census.R")

# Census comes from REDATAM microdata website (see https://redatam.org/es/microdatos)

data <- read_redatam(here::here("data", "census-2017", "bd", "CPVPER2017D.dicX"))

# Export only the whole census object
# Flatten all the data into one dataset preserving
# the hierarchy into one person-level table 
# (codes only; labels stay in data$*_labels_*)

out_dir <- here::here("data/parquet")
dir.create(out_dir, showWarnings = FALSE)
lf <- \(name) as_polars_lf(data[[name]])
lf("persona")$
  join(lf("hogar"), on = "hogar_ref_id", how = "left")$
  join(lf("vivienda"), on = "vivienda_ref_id", how = "left")$
  join(lf("distrito"), on = "distrito_ref_id", how = "left")$
  join(lf("provinci"), on = "provinci_ref_id", how = "left")$
  join(lf("departam"), on = "departam_ref_id", how = "left")$
  sink_parquet(file.path(out_dir, "census_2017.parquet"))
