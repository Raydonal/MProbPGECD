# Cap. 11: Número de recordes: um TCL de Lindeberg-Feller.
source("R/comum/gerador.R")
n <- 1000; R <- 1000
k <- 1:n
m <- sum(1 / k); v <- sum(1 / k - 1 / k^2)
cat(sprintf("n = %d: E(R_n) = H_n = %.3f, log n = %.3f\n",
            n, m, log(n)))
cat(sprintf("Var(R_n) = %.3f\n", v))
g <- gerador(2027)
u <- matrix(g$unif(R * n), R, n, byrow = TRUE)
rec <- apply(u, 1, function(x) sum(x == cummax(x)))
cat(sprintf("Simulacao (%d sequencias): media %.3f, variancia %.3f\n",
            R, mean(rec), var(rec)))
z <- (rec - m) / sqrt(v)
cat("P(Z <= z): simulada vs normal\n")
for (c0 in c(-1, 0, 1, 2))
  cat(sprintf("  z = %4.1f: %.3f  %.3f\n", c0, mean(z <= c0),
              pnorm(c0)))
cat(sprintf("P(R_n >= 12) simulada %.3f, normal c/ correcao %.3f\n",
            mean(rec >= 12),
            pnorm((11.5 - m) / sqrt(v), lower.tail = FALSE)))
