# The request's rule for anything shared outside the team: a cell of 1 to 9 people, deaths or patients
# loses its count and every estimate built on it. A zero stays, and a ratio over nobody (NaN) is missing
suppress_small <- \(tab) {
  tab <- as.data.table(tab)
  values <- intersect(c("estimate", "lo", "hi"), names(tab))
  tab[, (values) := map(.SD, \(x) fifelse(is.finite(x), x, NA_real_)), .SDcols = values]
  tab[between(n, 1, 9), c(values, "n") := NA]
  tab
}
