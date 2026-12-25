# Cap. 11: Método delta: a raiz estabiliza a variância da Poisson.
source("R/comum/gerador.R")
poisson_inv <- function(u, lam) {
  x <- numeric(length(u))
  for (i in seq_along(u)) {
    k <- 0; pk <- exp(-lam); F <- pk
    while (u[i] > F) { k <- k + 1; pk <- pk * lam / k; F <- F + pk }
    x[i] <- k
  }
  x
}
g <- gerador(2027)
n <- 50; R <- 2000
cat(sprintf("n = %d, %d replicas de cada media amostral\n", n, R))
cat("lambda   n*Var(media)   4n*Var(raiz(media))\n")
for (lam in c(1, 4, 16, 64)) {
  x <- matrix(poisson_inv(g$unif(R * n), lam), R, n, byrow = TRUE)
  m <- rowMeans(x)
  cat(sprintf("%6d   %12.3f   %12.3f\n", lam, n * var(m),
              4 * n * var(sqrt(m))))
}
