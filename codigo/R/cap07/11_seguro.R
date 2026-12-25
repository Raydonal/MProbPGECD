# Cap. 7: Prêmio de seguro e utilidade esperada.
source("R/comum/gerador.R")
perdas <- c(0, 5000, 60000)
probs <- c(0.88, 0.10, 0.02)
el <- sum(probs * perdas)
dl <- sqrt(sum(probs * perdas^2) - el^2)
cat(sprintf("E(L) = %.0f;  DP(L) = %.0f\n", el, dl))
for (w in c(80000, 150000, 1000000)) {
  ce <- exp(sum(probs * log(w - perdas)))
  cat(sprintf("w = %7d: prêmio máximo = %7.0f\n", as.integer(w),
              w - ce))
}
for (a in c(1e-5, 5e-5)) {
  pe <- log(sum(probs * exp(a * perdas))) / a
  cat(sprintf("prêmio exponencial, a = %.0e: %.0f\n", a, pe))
}
N <- 1000; R <- 1000; theta <- 0.10
g <- gerador(2027)
ruina <- 0
for (r in 1:R) {
  u <- g$unif(N)
  total <- 5000 * sum(u >= 0.88 & u < 0.98) + 60000 * sum(u >= 0.98)
  ruina <- ruina + (total > N * (1 + theta) * el)
}
cheb <- (N * dl^2) / ((N * dl^2) + (N * theta * el)^2)
cat(sprintf("\nN = %d apólices, carregamento %.0f%%\n", N,
            100 * theta))
cat(sprintf(paste0("P(sinistros > prêmios): simulada %.3f; ",
                   "Cantelli <= %.3f\n"), ruina / R, cheb))
z <- 2.326348
for (N in c(1000, 10000, 100000)) {
  cat(sprintf("N = %6d: carregamento ~ %.1f%%\n", as.integer(N),
              100 * z * dl / (sqrt(N) * el)))
}
