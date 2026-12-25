# Cap. 3: A maior corrida de caras em n lançamentos.
source("R/comum/gerador.R")
g <- gerador(2027)
reps <- 20; kmax <- 14
n <- 2^kmax
ks <- 4:kmax
res <- matrix(0, reps, length(ks))
for (r in 1:reps) {
  x <- g$unif(n) < 0.5
  corr <- integer(n); atual <- 0
  for (i in 1:n) {
    atual <- if (x[i]) atual + 1 else 0
    corr[i] <- atual
  }
  mx <- cummax(corr)
  res[r, ] <- mx[2^ks]
}
cat(sprintf("%d sequências de %d lançamentos\n", reps, n))
cat("    n   log2(n)  maior corrida média  min  max\n")
for (j in seq_along(ks)) {
  v <- res[, j]
  cat(sprintf("%5d  %6d  %18.2f  %3.0f  %3.0f\n", 2^ks[j], ks[j],
              mean(v), min(v), max(v)))
}
