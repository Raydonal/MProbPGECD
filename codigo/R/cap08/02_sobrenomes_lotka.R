# Cap. 8: A extinção dos sobrenomes segundo os dados de Lotka.
source("R/comum/gerador.R")

p0 <- 0.4825; c <- 0.5893        # ajuste de Lotka (EUA, 1920)
b <- (1 - p0) * (1 - c)          # normaliza: soma das p_k = 1
G <- function(s) p0 + b * s / (1 - c * s)
m <- (1 - p0) / (1 - c)
cat(sprintf("b = %.4f, média de filhos m = %.4f\n", b, m))
cat("Iteração q_n = G(q_{n-1}) = P(extinto até a geração n)\n")
q <- 0; marcos <- c(1, 2, 3, 5, 10, 20, 50, 100)
for (n in 1:100) {
  q <- G(q)
  if (n %in% marcos) cat(sprintf("  n = %3d   q_n = %.4f\n", n, q))
}
cat(sprintf("Raiz exata q = p0/c = %.4f\n", p0 / c))
for (k in c(1, 3, 10))
  cat(sprintf("P(sobrenome sobrevive | %2d fundadores) = %.4f\n",
              k, 1 - (p0 / c)^k))

g <- gerador(2027)
R <- 4000; ger <- 30; teto <- 200
extinto_em <- rep(ger + 1, R)
for (r in 1:R) {
  z <- 1
  for (n in 1:ger) {
    u <- g$unif(z)
    v <- (1 - u) / (1 - p0)
    k <- ifelse(u < p0, 0,
                1 + floor(log(pmin(v, 1)) / log(c)))
    z <- sum(k)
    if (z == 0) { extinto_em[r] <- n; break }
    if (z > teto) break
  }
}
qn <- numeric(ger); q <- 0
for (n in 1:ger) { q <- G(q); qn[n] <- q }
cat(sprintf("\nSimulação de %d linhagens (gerador portátil)\n", R))
for (n in c(1, 5, 10, 30))
  cat(sprintf("  extintas até a geração %2d: %.4f  (teoria %.4f)\n",
              n, mean(extinto_em <= n), qn[n]))
