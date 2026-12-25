# Cap. 11: Pesquisa eleitoral e margem de erro.
source("R/comum/gerador.R")
z <- qnorm(0.975)
cat("Margem de erro (95%, pior caso p = 1/2), em p.p.\n")
for (n in c(400, 1000, 2000, 3000, 10000))
  cat(sprintf("  n = %5d: +/- %.1f p.p.\n", n,
              100 * z * sqrt(0.25 / n)))
for (e in c(0.03, 0.02, 0.01))
  cat(sprintf("Margem de %.0f p.p. exige n = %d\n", 100 * e,
              ceiling(z^2 * 0.25 / e^2)))
p <- c(0.38, 0.33, 0.29)
n <- 1500
g <- gerador(2027)
u <- g$unif(n)
voto <- ifelse(u < p[1], 1, ifelse(u < p[1] + p[2], 2, 3))
ph <- tabulate(voto, 3) / n
cat(sprintf(paste0("\nAmostra simulada, n = %d: A = %.3f, B = %.3f,",
                   " outros = %.3f\n"), n, ph[1], ph[2], ph[3]))
for (j in 1:2) {
  m <- z * sqrt(ph[j] * (1 - ph[j]) / n)
  cat(sprintf("  IC 95%% para %s: [%.3f; %.3f]\n", c("A", "B")[j],
              ph[j] - m, ph[j] + m))
}
dif <- ph[1] - ph[2]
se <- sqrt((ph[1] + ph[2] - dif^2) / n)
cat(sprintf("  Diferenca A - B = %.3f, EP = %.4f\n", dif, se))
cat(sprintf("  IC 95%% da diferenca: [%.3f; %.3f]\n", dif - z * se,
            dif + z * se))
cat(sprintf("  EP ingenuo (soma das variancias) = %.4f\n",
            sqrt((ph[1] * (1 - ph[1]) + ph[2] * (1 - ph[2])) / n)))
