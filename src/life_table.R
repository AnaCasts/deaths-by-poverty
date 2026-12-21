# Abridged life table (Chiang) for age groups starting at `edad_min` (0, 1, 5, ..., the last one
# open). Those who die live a fraction of their interval: 0.1 at age 0, 0.4 at 1-4 and 0.5 after.
# Radix 1. `se` is the standard error of life expectancy by Chiang's method. A group with nobody has
# a death rate of 0; an open group with no deaths has no life expectancy, so ex is missing
life_table <- \(edad_min, muertes, poblacion) {
  k <- length(edad_min)
  n <- c(diff(edad_min), Inf)
  a <- fcase(edad_min == 0, 0.1, edad_min == 1, 0.4, default = 0.5)
  m <- fifelse(poblacion > 0, muertes / poblacion, 0)
  q <- pmin(1, n * m / (1 + (1 - a) * n * m))
  q[k] <- 1
  l <- cumprod(c(1, 1 - q[-k]))
  d <- l * q
  L <- n * (l - d) + a * n * d
  L[k] <- if (m[k] > 0) l[k] / m[k] else NA_real_
  e <- rev(cumsum(rev(L))) / l
  var_q <- fifelse(muertes > 0, q^2 * (1 - q) / muertes, 0)
  term <- l^2 * ((1 - a) * n + c(e[-1], 0))^2 * var_q
  term[k] <- 0
  data.table(edad_min, muertes, poblacion, mx = m, qx = q, lx = l, Lx = L, ex = e, se = sqrt(rev(cumsum(rev(term)))) / l)
}
