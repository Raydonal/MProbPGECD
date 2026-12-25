# Cap. 11: Erro de Monte Carlo e intervalo de confiança.
source("R/comum/gerador.R")
erf <- function(x) 2 * pnorm(x * sqrt(2)) - 1
I <- sqrt(pi) / 2 * erf(1)
cat(sprintf("Alvo: I = integral de exp(-x^2) em [0, 1] = %.6f\n", I))
g <- gerador(2027)
for (n in c(100, 10000)) {
  h <- exp(-g$unif(n)^2)
  est <- mean(h); ep <- sd(h) / sqrt(n)
  cat(sprintf(
    "n = %5d: estimativa %.5f, EP %.5f, IC 95%% [%.5f; %.5f]\n",
              n, est, ep, est - 1.96 * ep, est + 1.96 * ep))
}
sig <- sqrt(sqrt(pi / 8) * erf(sqrt(2)) - I^2)
cat(sprintf("DP exato de h(U): %.5f\n", sig))
e <- 0.001
cat(sprintf("n para meia-largura %g: %d\n", e,
            ceiling((1.96 * sig / e)^2)))
R <- 500; n <- 1000; cobre <- 0
for (r in 1:R) {
  h <- exp(-g$unif(n)^2)
  est <- mean(h); ep <- sd(h) / sqrt(n)
  cobre <- cobre + (abs(est - I) <= 1.96 * ep)
}
cat(sprintf("Cobertura em %d repeticoes (n = %d): %.3f\n",
            R, n, cobre / R))
