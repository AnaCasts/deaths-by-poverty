library(targets)

# Attached for every target (nanoparquet because data.table cannot write parquet)
packages <- c("data.table", "nanoparquet", "purrr")
# Needed by one function only, which calls them as package::function
single_use <- c("haven", "polars", "readxl", "redatam", "survey")

# Installing missing packages
needed <- c(packages, single_use)
to_install <- needed[purrr::map_lgl(needed, \(p) system.file(package = p) == "")]
if (length(to_install) > 0) {
  Sys.setenv(NOT_CRAN = "true") # lets polars fetch a prebuilt Rust library instead of compiling
  install.packages(
    to_install,
    repos = c("https://community.r-multiverse.org", "https://cloud.r-project.org")
  )
}

tar_option_set(packages = packages)

# Finished scripts only: each one defines a single function and runs nothing when sourced
tar_source(c(
  "src/import_census_2017.R",
  "src/import_census_2025.R",
  "src/enaho_cleaning.R",
  "src/gini.R",
  "src/gini_enaho.R",
  "src/clean_endes.R",
  "src/process_endes.R",
  "src/sensi_endes.R"
))

dir.create("data/parquet", showWarnings = FALSE)

# Every target is a file, so microdata stays in data/ and is never copied to _targets/
list(
  # Census 2017, one row per person
  # Census 2017 is not part of the analysis for the moment. Can be skipped
  #tar_target(
  #  census_2017_bd,
  #  list.files("data/census-2017/bd", full.names = TRUE),
  #  format = "file"
  #),
  #tar_target(
  #  census_2017,
  #  import_census_2017(census_2017_bd, "data/parquet/census_2017.parquet"),
  #  format = "file"
  #),

  # Census 2025, population by district
  tar_target(byarea_xlsx, "data/census-2025/byarea.xlsX", format = "file"),
  tar_target(bysex_xlsx, "data/census-2025/bysex.xlsX", format = "file"),
  tar_target(byage_xlsx, "data/census-2025/byage.xlsX", format = "file"),
  tar_target(
    census_2025_byarea,
    import_census_2025(byarea_xlsx, "area", "data/parquet/census_2025_byarea.parquet"),
    format = "file"
  ),
  tar_target(
    census_2025_bysex,
    import_census_2025(bysex_xlsx, "sexo", "data/parquet/census_2025_bysex.parquet"),
    format = "file"
  ),
  tar_target(
    census_2025_byage,
    import_census_2025(byage_xlsx, "edad", "data/parquet/census_2025_byage.parquet"),
    format = "file"
  ),

  # ENAHO 2025, one row per person
  tar_target(people_csv, "data/enaho-2025/Enaho01-2025-200.csv", format = "file"),
  tar_target(dwelling_csv, "data/enaho-2025/Enaho01-2025-100.csv", format = "file"),
  tar_target(sumaria_8g_csv, "data/enaho-2025/Sumaria-2025.csv", format = "file"),
  tar_target(sumaria_12g_csv, "data/enaho-2025/Sumaria-2025-12g.csv", format = "file"),
  tar_target(
    enaho_2025,
    enaho_cleaning(
      people_csv, dwelling_csv, sumaria_8g_csv, sumaria_12g_csv,
      "data/parquet/enaho_2025.parquet"
    ),
    format = "file"
  ),

  # Gini and spending quintile, one row per district
  tar_target(
    deflator_dta,
    "data/enaho-2025/Gasto2025/Bases/despacial_ldnew.dta",
    format = "file"
  ),
  tar_target(
    gini_enaho_2025,
    gini_enaho(enaho_2025, deflator_dta, "data/parquet/gini_enaho_2025.parquet"),
    format = "file"
  ),

  # ENDES 2025, one row per person aged 15 and over, plus its table of linkage checks
  tar_target(csalud01_csv, "data/endes-2025/CSALUD01_2025.csv", format = "file"),
  tar_target(rech0_csv, "data/endes-2025/RECH0_2025.csv", format = "file"),
  tar_target(rech4_csv, "data/endes-2025/RECH4_2025.csv", format = "file"),
  tar_target(rech23_csv, "data/endes-2025/RECH23_2025.csv", format = "file"),
  tar_target(
    endes_2025,
    clean_endes(
      csalud01_csv, rech0_csv, rech4_csv, rech23_csv,
      "data/parquet/endes_2025.parquet", "outputs/tabs/endes_2025_linkage.csv"
    ),
    format = "file"
  ),

  # Step 6 outputs by insurer and poverty quintile of the district. The Step 3 lookup (ubigeo,
  # quintil) is not built yet: "continue" lets the rest run, to be removed once the file exists
  tar_target(
    district_quintile,
    "data/parquet/district_quintile.parquet",
    format = "file",
    error = "continue"
  ),
  tar_target(
    endes_2025_outputs,
    process_endes(endes_2025[1], district_quintile, "outputs/tabs/endes_2025.csv"),
    format = "file",
    error = "continue"
  ),

  # Sensitivity analysis: the same outputs by household wealth quintile
  tar_target(
    endes_2025_sensi,
    sensi_endes(endes_2025[1], "outputs/tabs/endes_2025_sensi.csv"),
    format = "file"
  )
)
