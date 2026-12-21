# Poverty quintile (1 = poorest) of rows sorted from the poorest: each row goes whole to the quintile
# that holds its middle unit of `peso`, so a quintile misses a fifth of the total by at most one row
cut_quintile <- \(peso) findInterval((cumsum(peso) - peso / 2) / sum(peso), c(0.2, 0.4, 0.6, 0.8)) + 1L
