# Cap. 10: Pesquisa eleitoral: a LGN e a margem de erro.
source("R/comum/gerador.R")
p <- 0.52; n <- 1000; R <- 1000
g <- gerador(2027)
est <- sapply(1:R, function(i) mean(g$unif(n) < p))
me <- 1.96 * sqrt(0.25 / n)
cat(sprintf("p = %g, n = %d, %d pesquisas simuladas\n", p,
            as.integer(n), as.integer(R)))
cat(sprintf("média das estimativas = %.4f\n", mean(est)))
cat(sprintf("dp das estimativas = %.4f (teórico %.4f)\n", sd(est),
            sqrt(p * (1 - p) / n)))
cat(sprintf("margem de erro 1,96 sqrt(1/(4n)) = %.4f\n", me))
cat(sprintf("fração com |p_hat - p| <= margem: %.3f\n",
            mean(abs(est - p) <= me)))
cat(sprintf("fração com candidato 'atrás' (p_hat < 0,5): %.3f\n",
            mean(est < 0.5)))
cat(sprintf("exato P(p_hat < 0,5) = %.4f\n", pbinom(499, n, p)))
for (m in c(0.03, 0.02, 0.01))
  cat(sprintf("n para margem %.2f: %d\n", m,
              as.integer(ceiling((1.96 / (2 * m))^2))))
