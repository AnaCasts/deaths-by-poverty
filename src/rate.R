# One row of a checks table: how many values of x are TRUE, out of those that are not missing
rate <- \(check, x) data.table(
  check, n = sum(x, na.rm = TRUE), of = sum(!is.na(x)), pct = round(100 * mean(x, na.rm = TRUE), 1)
)
