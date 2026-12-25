# Cap. 1: Aniversários e colisões de funções de hash.
source("R/comum/gerador.R")
p_col <- function(n, N = 365)   # P(ao menos uma coincidência)
  1 - exp(sum(log1p(-(0:(n - 1)) / N)))

cat("  n   exata   aprox. 1-exp(-n(n-1)/(2N))\n")
for (n in c(10, 20, 23, 30, 40, 50, 57, 70)) {
  ap <- 1 - exp(-n * (n - 1) / 730)
  cat(sprintf("%3d %7.4f %9.4f\n", n, p_col(n), ap))
}

menor_n <- function(alvo, N) {
  s <- 0; n <- 0
  while (1 - exp(s) < alvo) { s <- s + log1p(-n / N); n <- n + 1 }
  n
}
cat(sprintf("Menor n com P >= 0,5:  %d\n", menor_n(0.5, 365)))
cat(sprintf("Menor n com P >= 0,99: %d\n", menor_n(0.99, 365)))

g <- gerador(2027)
R <- 20000; n <- 23
dias <- matrix(floor(365 * g$unif(R * n)), R, n, byrow = TRUE)
col <- mean(apply(dias, 1, function(d) anyDuplicated(d) > 0))
cat(sprintf("Simulação (%d grupos de 23): %.4f\n", R, col))

cat("\nHash de b bits: n para P(colisão) = 1/2\n")
cat(sprintf("b = 32 exato: %d\n", menor_n(0.5, 2^32)))
for (b in c(32, 64, 128))
  cat(sprintf("b = %3d aprox.: %.4g\n", b, sqrt(2 * log(2) * 2^b)))
p <- 1e-9
cat(sprintf("UUID v4 (122 bits), n para P = 1e-9: %.3g\n",
            sqrt(2 * 2^122 * p)))
