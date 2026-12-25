# Cap. 11: Teste A/B: tamanho de amostra e poder pelo TCL.
source("R/comum/gerador.R")
p1 <- 0.10; p2 <- 0.11; alfa <- 0.05; poder <- 0.80
za <- qnorm(1 - alfa / 2); zb <- qnorm(poder)
pb <- (p1 + p2) / 2; d <- p2 - p1
n <- ((za * sqrt(2 * pb * (1 - pb)) +
       zb * sqrt(p1 * (1 - p1) + p2 * (1 - p2))) / d)^2
n <- ceiling(n)
cat(sprintf("Conversao A = %.2f, B = %.2f (efeito %.3f)\n",
            p1, p2, d))
cat(sprintf("z(1-alfa/2) = %.3f, z(poder) = %.3f\n", za, zb))
cat(sprintf("n por grupo = %d  (total %d)\n", n, 2 * n))
poder_n <- function(m) {
  se0 <- sqrt(2 * pb * (1 - pb) / m)
  se1 <- sqrt((p1 * (1 - p1) + p2 * (1 - p2)) / m)
  pnorm((za * se0 - d) / se1, lower.tail = FALSE) +
    pnorm((-za * se0 - d) / se1)
}
cat("\nn por grupo    poder aproximado\n")
for (m in c(2000, 5000, 10000, n, 20000, 30000))
  cat(sprintf("%11d    %.3f\n", m, poder_n(m)))
for (dd in c(0.005, 0.02)) {
  q2 <- p1 + dd; pbb <- (p1 + q2) / 2
  nn <- ((za * sqrt(2 * pbb * (1 - pbb)) +
          zb * sqrt(p1 * (1 - p1) + q2 * (1 - q2))) / dd)^2
  cat(sprintf("efeito %.3f: n por grupo = %d\n", dd, ceiling(nn)))
}
g <- gerador(2027)
R <- 400; m <- n; rej <- 0
for (r in 1:R) {
  xa <- sum(g$unif(m) < p1)
  xb <- sum(g$unif(m) < p2)
  pp <- (xa + xb) / (2 * m)
  zt <- (xb - xa) / m / sqrt(2 * pp * (1 - pp) / m)
  rej <- rej + (abs(zt) > za)
}
cat(sprintf("\nSimulacao (%d testes, n = %d): poder = %.3f\n",
            R, m, rej / R))
