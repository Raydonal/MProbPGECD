# Cap. 13: Modelo de configuração e o paradoxo da amizade.
source("R/comum/gerador.R")
graus_poisson <- function(n, lam, g) {
  sapply(g$unif(n), function(u) {
    k <- 0; pk <- exp(-lam); f <- pk
    while (u > f) { k <- k + 1; pk <- pk * lam / k; f <- f + pk }
    k
  })
}
# cauda P(D >= k) ~ k^(-1,5), truncada em kmax
graus_pareto <- function(n, kmax, g)
  pmin(floor(1.5 * g$unif(n)^(-2 / 3)), kmax)
# pareamento uniforme das semiarestas (Fisher-Yates); vértices 1..n
pareamento <- function(d, g) {
  s <- rep(seq_along(d), d)
  for (i in (length(s) - 1):1) {
    j <- floor(g$unif(1) * (i + 1))
    tmp <- s[i + 1]; s[i + 1] <- s[j + 1]; s[j + 1] <- tmp
  }
  matrix(s, ncol = 2, byrow = TRUE)
}
n <- 2000; R <- 100
g <- gerador(2027)
seqs <- list()
seqs[["Poisson(4)"]] <- graus_poisson(n, 4, g)
seqs[["Pareto"]] <- graus_pareto(n, 100, g)
for (nome in names(seqs)) {
  d <- seqs[[nome]]
  if (sum(d) %% 2 == 1) d[1] <- d[1] + 1
  M <- sum(d); b <- d * (d - 1) / 2; nu <- 2 * sum(b) / M
  el <- sum(b) / (M - 1)
  em <- (sum(b)^2 - sum(b^2)) / ((M - 1) * (M - 3))
  laco <- 0; mult <- 0
  for (r in 1:R) {
    ar <- pareamento(d, g)
    lc <- ar[, 1] == ar[, 2]; laco <- laco + sum(lc)
    a <- pmin(ar[!lc, 1], ar[!lc, 2]); cc <- pmax(ar[!lc, 1],
                                                  ar[!lc, 2])
    m <- table(paste(a, cc)); mult <- mult + sum(m * (m - 1) / 2)
    if (r == 1) {
      sv <- tabulate(ar[, 1], n) * 0
      sv <- sv + tapply(d[ar[, 2]], factor(ar[, 1], 1:n), sum,
                        default = 0)
      sv <- sv + tapply(d[ar[, 1]], factor(ar[, 2], 1:n), sum,
                        default = 0)
    }
  }
  menos <- sum(d > 0 & d < sv / pmax(d, 1)); pos <- sum(d > 0)
  cat(sprintf("%s: n = %d, grau máximo %d, nu = %.3f\n", nome, n,
              max(d), nu))
  cat(sprintf("  laços: média %.3f, exato %.3f, nu/2 = %.3f\n",
              laco / R, el, nu / 2))
  cat(sprintf("  paralelas: média %.2f, exato %.2f, nu^2/4 = %.2f\n",
              mult / R, em, nu^2 / 4))
  cat(sprintf("  grau médio %.3f; de um vizinho %.3f\n", M / n,
              sum(d^2) / M))
  cat(sprintf("  com menos amigos que seus amigos (média): %.3f\n",
              menos / pos))
}
