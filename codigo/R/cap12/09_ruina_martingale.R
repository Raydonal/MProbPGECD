# Cap. 12: Ruína do jogador e a estratégia de dobrar a aposta.
source("R/comum/gerador.R")
p <- 18 / 37; q <- 1 - p  # roleta europeia, no vermelho
sucesso <- function(i, N, p) {               # P(atingir N antes de 0)
  r <- (1 - p) / p
  if (r == 1) i / N else (r^i - 1) / (r^N - 1)
}
cat("Probabilidade de dobrar o capital na roleta (p = 18/37)\n")
cat(sprintf("Apostas de 10%% (10 -> 20 unidades) : %.4f\n",
            sucesso(10, 20, p)))
cat(sprintf("Apostas de 1%%  (100 -> 200)        : %.4f\n",
            sucesso(100, 200, p)))
cat(sprintf("Tudo numa só aposta (jogo ousado)  : %.4f\n", p))
# Jogo justo: simulação de 0 a +-10 (de 10 a 0 ou 20)
g <- gerador(2027)
J <- 2000; ganhou <- dur <- numeric(J)
for (j in 1:J) {
  s <- 10; n <- 0
  while (s > 0 && s < 20) {
    s <- s + if (g$unif(1) < 0.5) 1 else -1; n <- n + 1
  }
  ganhou[j] <- s == 20; dur[j] <- n
}
cat(sprintf("\nJogo justo, de 10 a 0 ou 20 (%d jogos)\n", J))
cat(sprintf("P(chegar a 20): simulada %.4f ; exata %.4f\n",
            mean(ganhou), 0.5))
cat(sprintf("Duração média : simulada %.2f ; exata i(N-i) = %d\n",
            mean(dur), 100))
# Estratégia "martingale": capital 1023 = 1 + 2 + ... + 512
s10 <- 1 - q^10                              # P(ciclo termina em +1)
cat("\nDobrar a aposta com 1023 fichas (até 10 derrotas seguidas)\n")
cat(sprintf("P(perder 10 seguidas)     = %.5f\n", q^10))
cat(sprintf("Ganho esperado por ciclo  = %.4f fichas\n",
            s10 - 1023 * q^10))
k <- 0:99
Enoite <- 100 * s10^100 + sum(s10^k * (1 - s10) * (k - 1023))
cat(sprintf("P(noite com +100)         = %.4f\n", s10^100))
cat(sprintf("Ganho esperado na noite   = %.2f fichas\n", Enoite))
noites <- 1000; res <- numeric(noites)
for (m in 1:noites) {
  k <- 0
  repeat {
    perdas <- 0
    while (perdas < 10 && g$unif(1) >= p) perdas <- perdas + 1
    if (perdas == 10) { res[m] <- k - 1023; break }
    k <- k + 1
    if (k == 100) { res[m] <- 100; break }
  }
}
cat(sprintf("Simulação de %d noites: P(+100) = %.4f, média = %.2f\n",
            noites, mean(res == 100), mean(res)))
