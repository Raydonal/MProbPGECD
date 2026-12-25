# Cap. 7: Quantas figurinhas para completar o álbum da Copa?
source("R/comum/gerador.R")
n <- 980; pacote <- 7
H <- sum(1 / (1:n)); H2 <- sum(1 / (1:n)^2)
et <- n * H
dp <- sqrt(n^2 * H2 - n * H)
cat(sprintf("Álbum com n = %d figurinhas\n", n))
cat(sprintf("E(T) = n H_n = %.1f figurinhas (~ %.0f pacotes de %d)\n",
            et, et / pacote, pacote))
cat(sprintf("DP(T) = %.1f;  n log n + 0,5772 n = %.1f\n", dp,
            n * log(n) + 0.5772 * n))
for (m in c(10, 50, 100)) {
  Hm <- sum(1 / (1:m))
  cat(sprintf(paste0("m = %3d: últimas m custam %7.1f; ",
                     "parar e pedir as m: %7.1f\n"),
              m, n * Hm, n * (H - Hm) + m))
}
for (c0 in c(2, 3)) {
  cat(sprintf("Cantelli: P(T >= E T + %d DP) <= %.3f\n", c0,
              1 / (1 + c0^2)))
}
# Simulação: T = soma de geométricas (tempo para cada nova)
g <- gerador(2027)
R <- 1000
T <- numeric(R)
pk <- (n - (0:(n - 1))) / n
for (r in 1:R) {
  u <- g$unif(n - 1)
  espera <- 1 + floor(log(u) / log(1 - pk[-1]))
  T[r] <- 1 + sum(espera)
}
cat(sprintf("\nSimulação de %d álbuns\n", R))
cat(sprintf("média %.1f, DP %.1f\n", mean(T), sd(T)))
q <- quantile(T, c(0.05, 0.5, 0.95))
cat(sprintf("quantis 5%%, 50%%, 95%%: %.0f, %.0f, %.0f\n", q[1], q[2],
            q[3]))
cat(sprintf("P(T > E T + 2 DP) simulada: %.3f\n",
            mean(T > et + 2 * dp)))
