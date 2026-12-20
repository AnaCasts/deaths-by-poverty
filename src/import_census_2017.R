# Census comes from REDATAM microdata website (see https://redatam.org/es/microdatos)

# Export only the whole census object
# Flatten all the data into one dataset preserving
# the hierarchy into one person-level table 
# (codes only; labels stay in data$*_labels_*)
import_census_2017 <- \(bd_files, out_file) {
  data <- redatam::read_redatam(grep("\\.dicX$", bd_files, value = TRUE))

  tables <- c("persona", "hogar", "vivienda", "distrito", "provinci", "departam")
  lf <- map(set_names(tables), \(name) {
    path <- file.path(tempdir(), paste0(name, ".parquet"))
    gc() # R does not see polars memory, so free the previous table by hand
    polars::as_polars_df(data[[name]])$write_parquet(path)
    data[[name]] <<- NULL # <<- frees the table itself, <- would only change a copy
    polars::pl$scan_parquet(path)
  })

  lf$persona$
    join(lf$hogar, on = "hogar_ref_id", how = "left")$
    join(lf$vivienda, on = "vivienda_ref_id", how = "left")$
    join(lf$distrito, on = "distrito_ref_id", how = "left")$
    join(lf$provinci, on = "provinci_ref_id", how = "left")$
    join(lf$departam, on = "departam_ref_id", how = "left")$
    sink_parquet(out_file)

  out_file
}
