# Cap. 9: A urna de Pólya é um martingal.
source("R/comum/gerador.R")
# Começa com 1 bola vermelha e 1 azul; a bola sorteada volta
# acompanhada de outra da mesma cor. M_t = fração de vermelhas.
g <- gerador(2027)
caminhos <- 2000; passos <- 500
verm <- rep(1, caminhos)
total <- 2
cat(sprintf("%d urnas\n", caminhos))
for (t in 1:passos) {
  u <- g$unif(caminhos)
  verm <- verm + (u < verm / total)
  total <- total + 1
  if (t %in% c(1, 10, 100, 500)) {
    M <- verm / total
    cat(sprintf("t = %3d: média de M_t = %.4f  dp = %.4f\n", t,
                mean(M), sqrt(mean((M - mean(M))^2))))
  }
}
cat("Distribuição de M_500 por faixas (limite: uniforme):\n")
cont <- tabulate(pmin(floor(5 * M), 4) + 1, 5)
for (j in 0:4)
  cat(sprintf("  [%.1f, %.1f): %.3f\n", j / 5, (j + 1) / 5,
              cont[j + 1] / caminhos))
