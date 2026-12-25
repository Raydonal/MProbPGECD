# Cap. 11: Overbooking: a chance de faltar assento.
source("R/comum/gerador.R")
v <- 200; lug <- 190; p <- 0.92
mu <- v * p; dp <- sqrt(v * p * (1 - p))
cat(sprintf("Vendidas %d, assentos %d, comparecimento p = %g\n",
            v, lug, p))
cat(sprintf("E(S) = %.1f   DP(S) = %.3f\n", mu, dp))
exato <- pbinom(lug, v, p, lower.tail = FALSE)
sem <- pnorm((lug - mu) / dp, lower.tail = FALSE)
com <- pnorm((lug + 0.5 - mu) / dp, lower.tail = FALSE)
cat(sprintf("P(S > %d) exata (binomial)      = %.4f\n", lug, exato))
cat(sprintf("TCL sem correcao de continuidade   = %.4f\n", sem))
cat(sprintf("TCL com correcao de continuidade   = %.4f\n", com))

g <- gerador(2027)
R <- 5000
u <- matrix(g$unif(R * v), R, v, byrow = TRUE)
S <- rowSums(u < p)
cat(sprintf("Simulacao (%d voos): %.4f\n", R, mean(S > lug)))

cat("\nVendas  P(faltar) exata  TCL c/ correcao\n")
for (m in seq(195, 210, by = 3)) {
  mm <- m * p; dd <- sqrt(m * p * (1 - p))
  cat(sprintf("%5d   %10.4f   %10.4f\n", m,
              pbinom(lug, m, p, lower.tail = FALSE),
              pnorm((lug + 0.5 - mm) / dd, lower.tail = FALSE)))
}
m <- lug
while (pbinom(lug, m + 1, p, lower.tail = FALSE) <= 0.05) m <- m + 1
cat(sprintf("\nMaximo de vendas com P(faltar) <= 5%%: %d\n", m))
cat(sprintf("  P(faltar) com %d vendas = %.4f\n", m,
            pbinom(lug, m, p, lower.tail = FALSE)))
