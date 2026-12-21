library(targets)

# Attached for every target (nanoparquet because data.table cannot write parquet)
packages <- c("data.table", "nanoparquet", "purrr")
# Needed by one function only, which calls them as package::function
single_use <- c("haven", "polars", "readxl", "redatam", "survey", "survival")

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
  "src/poverty_cleaning.R",
  "src/clean_endes.R",
  "src/process_endes.R",
  "src/sensi_endes.R",
  "src/rate.R",
  "src/clean_fissal_services.R",
  "src/fissal_facilities.R",
  "src/process_fissal.R",
  "src/death_cleaning.R",
  "src/death_process.R"
))

dir.create("data/parquet", showWarnings = FALSE)

# Every target is a file, so microdata stays in data/ and is never copied to _targets/
list(
  # Census 2017, one row per person
  tar_target(
    census_2017_bd,
    list.files("data/census-2017/bd", full.names = TRUE),
    format = "file"
  ),
  tar_target(
    census_2017,
    import_census_2017(census_2017_bd, "data/parquet/census_2017.parquet"),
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

  # Step 3 lookup: poverty quintile of each district (1 = poorest), from INEI's 2018 poverty map
  # weighted by census 2017 adults
  tar_target(poverty_csv, "data/poverty-2018/poverty_map_2018.csv", format = "file"),
  tar_target(
    district_quintile,
    poverty_cleaning(poverty_csv, census_2017, "data/parquet/district_quintile.parquet"),
    format = "file"
  ),

  # Step 7 deaths: MINSA's SINADEF open-data file, dictionary in
  # .claude/sinadef-dictionary/DICCIONARIO DATOS ABIERTOS.pdf. A newer download with the same name
  # reruns everything, and death_cleaning() stops if a past year changed
  tar_target(sinadef_csv, "data/sinadef-2025/SINADEF_DATOS_ABIERTOS.csv", format = "file"),
  tar_target(
    sinadef,
    death_cleaning(
      sinadef_csv, "data/parquet/sinadef_2023_2025.parquet", "outputs/tabs/sinadef_checks.csv"
    ),
    format = "file"
  ),
  # Output 7e: CKD deaths on any cause line by year, insurance, sex and age group (counts only)
  tar_target(
    erc_deaths,
    death_process(sinadef[1], "outputs/tabs/sinadef_erc_2023_2025.csv"),
    format = "file"
  ),

  # Step 6 outputs by insurer and poverty quintile of the district. ENDES 2025 may hold districts
  # created after the 2017 census, which have no quintile yet: "continue" lets the rest run if
  # process_endes() stops on one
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
  ),

  # Step 5: FISSAL services for end-stage CKD (SIS). 2022 is the most complete year on hand: the
  # file named 2026 holds attentions from 2018 and 2019, whatever its metadata say
  tar_target(fissal_irc_2022_csv, "data/fissal-2025/atenciones-irc-2022.csv", format = "file"),
  tar_target(
    fissal_services,
    clean_fissal_services(
      fissal_irc_2022_csv, "data/parquet/fissal_services.parquet",
      "outputs/tabs/fissal_services_checks.csv"
    ),
    format = "file"
  ),
  tar_target(
    fissal_ipress,
    fissal_facilities(
      fissal_services[1], district_quintile, "data/parquet/fissal_facilities.parquet",
      "outputs/tabs/fissal_facilities_checks.csv"
    ),
    format = "file"
  ),
  tar_target(
    fissal_outputs,
    process_fissal(
      fissal_services[1], fissal_ipress[1], "outputs/tabs/fissal_2022.csv",
      "outputs/tabs/fissal_2022_department.csv", year = 2022
    ),
    format = "file"
  )
)
