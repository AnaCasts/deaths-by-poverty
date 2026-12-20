# Weighted Gini from the Lorenz curve. n / (n - 1) corrects the downward bias of
# small samples, because districts have few sampled households
gini <- \(x, w) {
  n <- length(x)
  if (n < 2) return(NA_real_)
  w <- w[order(x)]
  x <- sort(x)
  pop <- cumsum(w) / sum(w)
  lorenz <- cumsum(w * x) / sum(w * x)
  (1 - sum(diff(c(0, pop)) * (lorenz + c(0, lorenz[-n])))) * n / (n - 1)
}
