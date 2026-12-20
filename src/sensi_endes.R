# Sensitivity analysis of Step 6: the same outputs by household wealth quintile (HV270)
# instead of the poverty quintile of the district
sensi_endes <- \(endes_file, out_file) {
  process_endes(endes_file, quintile_file = NULL, out_file, by = "hv270")
}
