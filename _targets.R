library(targets)

# Attached for every target (nanoparquet because data.table cannot write parquet)
packages <- c("data.table", "nanoparquet", "purrr")
# Needed by one function only, which calls them as package::function
single_use <- c("haven", "kableExtra", "polars", "readxl", "redatam", "survey", "survival", "tinytex")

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
  "src/process_fissal.R",
  "src/death_cleaning.R",
  "src/death_process.R",
  "src/suppress_small.R",
  "src/egfr.R",
  "src/clean_essalud.R",
  "src/import_census_2025.R",
  "src/read_redatam_cross.R",
  "src/import_census_2025_cross.R",
  "src/census_outputs.R",
  "src/cut_quintile.R",
  "src/poverty_outputs.R",
  "src/results.R",
  "src/plain.R",
  "src/death_quintile.R",
  "src/process_ckd_deaths.R",
  "src/life_table.R",
  "src/process_mortality.R",
  "src/renipress.R",
  "src/fissal_patients.R",
  "src/process_fissal_public.R",
  "src/fissal_2024.R",
  "src/kidney_failure_sis.R",
  "src/essalud_facilities.R",
  "src/process_essalud.R"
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

  # Public reference files, made or downloaded once (see docs/superpowers/plans/2026-12-21-results-tables.md):
  # RENIEC-INEI district codes with the 2018 map's point estimates (github.com/jmcastagnetto/
  # ubigeo-peru-aumentado, a783fa6), SUSALUD's facility register, RENIEC's 2023 deaths by department
  # (INEI), GBD 2023 disability by age and sex for Peru, and the 19 districts created after 2017
  tar_target(ubigeo_csv, "data/reference/ubigeo_distrito.csv", format = "file"),
  tar_target(renipress_csv, "data/reference/renipress_2026-11-30.csv", format = "file"),
  tar_target(reniec_2023_csv, "data/reference/reniec_2023.csv", format = "file"),
  tar_target(yld_csv, "data/reference/gbd_2023_yld_peru.csv", format = "file"),
  tar_target(new_districts_csv, "data/reference/new_districts.csv", format = "file"),

  # Census 2025 (INEI's public portal): one-way district tables by age and sex, and 104 cross-tabs by
  # district, insurance, sex and age that rebuild the denominators by poverty quintile
  tar_target(bysex_xlsx, "data/census-2025/bysex.xlsX", format = "file"),
  tar_target(byage_xlsx, "data/census-2025/byage.xlsX", format = "file"),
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
  tar_target(
    census_2025_cruces,
    list.files("data/census-2025/cruces", pattern = "\\.xlsx$", full.names = TRUE),
    format = "file"
  ),
  tar_target(
    census_2025_cross,
    import_census_2025_cross(
      census_2025_cruces, census_2025_byage, census_2025_bysex, "data/parquet/census_2025_cross.parquet",
      "data/parquet/census_2025_residence.parquet"
    ),
    format = "file"
  ),
  # Outputs P1 to P4 and the district lookup, with the 2018 point estimates and 2025 adults
  tar_target(
    poverty_results,
    poverty_outputs(
      district_quintile, ubigeo_csv, new_districts_csv, census_2025_cross[1], "outputs/tabs/district_quintile.csv",
      "outputs/tabs/poverty_2018.csv"
    ),
    format = "file"
  ),
  # Outputs R1 to R5, and the population by quintile, insurance, sex and age behind every rate
  tar_target(
    census_2025_outputs,
    census_outputs(
      census_2025_cross[1], census_2025_cross[2], district_quintile, new_districts_csv,
      "data/parquet/population_quintile.parquet", "outputs/tabs/census_2025.csv"
    ),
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

  # Steps 1 and 2: EsSalud outpatient lab data (open data from datosabiertos.gob.pe, dictionary in
  # .claude/essalud-dictionary/), one row per patient and day with a creatinine result
  tar_target(essalud_csv, "data/essalud/dataset-202001-202404.csv", format = "file"),
  tar_target(
    essalud_labs,
    clean_essalud(
      essalud_csv, "data/parquet/essalud_labs.parquet", "outputs/tabs/essalud_profile.csv",
      "outputs/tabs/essalud_flow.csv"
    ),
    format = "file"
  ),

  # 2022 deaths, the year of FISSAL's clinic file, for D8 and F4. Totals of the Observatorio de
  # Mortalidad del Peru from MINSA's file of 2026-12-02, as for the other years
  tar_target(
    sinadef_2022,
    death_cleaning(
      sinadef_csv, "data/parquet/sinadef_2022.parquet", "outputs/tabs/sinadef_2022_checks.csv",
      expected = data.table(anio = 2022L, muertes = 160979L, renal = 4504L)
    ),
    format = "file"
  ),
  # Deaths by poverty quintile of the district of residence, with RENIEC codes converted to INEI's
  tar_target(
    deaths_quintile,
    death_quintile(
      c(sinadef[1], sinadef_2022[1]), ubigeo_csv, district_quintile, new_districts_csv,
      "data/parquet/deaths_quintile.parquet", "outputs/tabs/deaths_quintile_checks.csv"
    ),
    format = "file"
  ),
  # Outputs D1 (registration by department) and D7 (CKD deaths at 60 and over)
  tar_target(
    ckd_deaths,
    process_ckd_deaths(
      deaths_quintile[1], c(sinadef[2], sinadef_2022[2]), reniec_2023_csv, census_2025_outputs[1],
      "outputs/tabs/sinadef_ckd.csv"
    ),
    format = "file"
  ),

  # Outputs D2 to D6: life tables, mortality ratio, Gompertz fit, life expectancy and HALE. 2025 is the
  # main year; 2023-2025, as the sheet asks, is a sensitivity analysis: 2023 misses deaths, more so in
  # poor departments
  tar_target(
    mortality,
    process_mortality(
      deaths_quintile[1], census_2025_outputs[1], yld_csv, "outputs/tabs/mortality_2025.csv",
      "outputs/tabs/life_tables.csv"
    ),
    format = "file"
  ),
  tar_target(
    mortality_sensi,
    process_mortality(
      deaths_quintile[1], census_2025_outputs[1], yld_csv, "outputs/tabs/mortality_2023_2025.csv",
      "outputs/tabs/life_tables_2023_2025.csv", anios = 2023:2025
    ),
    format = "file"
  ),

  # Level of care and quintile of each facility of the EsSalud lab file, from SUSALUD's register
  tar_target(
    essalud_ipress,
    essalud_facilities(
      essalud_labs[1], renipress_lookup, "data/parquet/essalud_facilities.parquet",
      "outputs/tabs/essalud_facilities_checks.csv"
    ),
    format = "file"
  ),

  # Step 4 outputs, the sheet's "Gap" inputs: 2023 is the last complete year (the file ends in April
  # 2024), and nephrology's values of SERVICIO_HOSPITALARIO come from the profile
  tar_target(
    essalud_outputs,
    process_essalud(
      essalud_labs[1], essalud_ipress[1], census_2025_outputs[1], "outputs/tabs/essalud_2023.csv",
      anio = 2023L, nefrologia = c("NEFROLOGIA", "NEFROLOGIA PEDIATRICA")
    ),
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

  # Step 5: FISSAL (SIS) kidney care, public open data. atenciones-irc-2022.csv holds haemodialysis
  # sessions in the private clinics FISSAL contracts, all of 2022; dialisis-2025.csv is the 2025 IRC
  # file of public hospitals; dialisis-2024.csv, private haemodialysis from January to May 2024. The
  # old file named 2026 was the 2019 one. SUSALUD's register gives each facility's district and level
  tar_target(
    renipress_lookup,
    renipress(renipress_csv, district_quintile, new_districts_csv, "data/parquet/renipress.parquet"),
    format = "file"
  ),
  tar_target(fissal_irc_2022_csv, "data/fissal-2025/atenciones-irc-2022.csv", format = "file"),
  tar_target(fissal_irc_2025_csv, "data/fissal-2025/dialisis-2025.csv", format = "file"),
  tar_target(
    fissal_services_2025,
    clean_fissal_services(
      fissal_irc_2025_csv, "data/parquet/fissal_services_2025.parquet",
      "outputs/tabs/fissal_services_2025_checks.csv", tarifa_sesion = 285.77
    ),
    format = "file"
  ),
  tar_target(
    fissal_services,
    clean_fissal_services(
      fissal_irc_2022_csv, "data/parquet/fissal_services.parquet",
      "outputs/tabs/fissal_services_checks.csv"
    ),
    format = "file"
  ),
  # Outputs F1, F2, F5 and F7 from the private clinics in 2022, one row per adult patient first
  tar_target(
    fissal_patients_2022,
    fissal_patients(fissal_services[1], renipress_lookup, "data/parquet/fissal_patients_2022.parquet", year = 2022),
    format = "file"
  ),
  tar_target(
    fissal_outputs,
    process_fissal(
      fissal_patients_2022, census_2025_outputs[1], "outputs/tabs/fissal_2022.csv",
      "outputs/tabs/fissal_2022_department.csv", year = 2022
    ),
    format = "file"
  ),

  # Outputs F1, F3, F7 and F8 from the public hospitals in 2025, and a check of F1 and F2 with the
  # private clinics' 2024 file
  tar_target(
    fissal_patients_2025,
    fissal_patients(fissal_services_2025[1], renipress_lookup, "data/parquet/fissal_patients_2025.parquet", year = 2025),
    format = "file"
  ),
  tar_target(
    fissal_public,
    process_fissal_public(fissal_patients_2025, census_2025_outputs[1], "outputs/tabs/fissal_public_2025.csv"),
    format = "file"
  ),
  tar_target(fissal_2024_csv, "data/fissal-2025/dialisis-2024.csv", format = "file"),
  tar_target(
    fissal_check_2024,
    fissal_2024(fissal_2024_csv, renipress_lookup, "outputs/tabs/fissal_2024_check.csv"),
    format = "file"
  ),

  # Outputs D8 and F4: SIS kidney failure that reaches dialysis, with 2022 deaths and clinics
  tar_target(
    kidney_failure,
    kidney_failure_sis(deaths_quintile[1], fissal_patients_2022, "outputs/tabs/kidney_failure_sis.csv"),
    format = "file"
  ),

  # The statistician's sheet in one long CSV and one PDF of tables, from every step's long CSV
  tar_target(
    outputs_index_xlsx, ".claude/Statistician outputs poverty map, census, SINADEF, FISSAL.xlsx", format = "file"
  ),
  tar_target(
    results_pdf,
    results(
      outputs_index_xlsx,
      c(
        census_2025_outputs[2], poverty_results[2], endes_2025_outputs, ckd_deaths, mortality[1], mortality_sensi[1],
        fissal_outputs[1], fissal_public, fissal_check_2024, kidney_failure, essalud_outputs
      ),
      "outputs/tabs/results.csv", "outputs/tabs/results.pdf"
    ),
    format = "file"
  )
)
