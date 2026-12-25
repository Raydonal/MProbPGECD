# Cap. 10: Seguros e o princípio da mutualidade.
source("R/comum/gerador.R")
p <- 0.02; media <- 10000      # P(sinistro) e média (exponencial)
mu <- p * media                # perda esperada por apólice
premio <- 1.1 * mu             # carregamento de 10%
dp <- sqrt(p * 2 * media^2 - mu^2)
cat(sprintf("perda esperada por apólice = %.0f; prêmio = %.0f\n",
            mu, premio))
cat(sprintf("desvio-padrão da perda por apólice = %.1f\n", dp))

g <- gerador(2027)
R <- 200
carteira <- function(N) {      # perda média por apólice
  u <- g$unif(N)
  k <- sum(u < p)
  sum(-media * log(g$unif(k))) / N
}
cat("\n      N  perda média  dp entre réplicas  P(ruína) sim.  TCL\n")
for (N in c(100, 1000, 10000)) {
  L <- sapply(1:R, function(i) carteira(N))
  tcl <- pnorm((premio - mu) * sqrt(N) / dp, lower.tail = FALSE)
  cat(sprintf("%7d %12.1f %18.1f %14.3f %6.3f\n", as.integer(N),
              mean(L), sd(L), mean(L > premio), tcl))
}
cat("\nP(ruína) pelo TCL para carteiras maiores\n")
for (N in c(100000, 1000000))
  cat(sprintf("N = %7d: %.2e\n", as.integer(N),
              pnorm((premio - mu) * sqrt(N) / dp,
                    lower.tail = FALSE)))
