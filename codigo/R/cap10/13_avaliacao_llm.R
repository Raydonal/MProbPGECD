# Cap. 10: Avaliar um modelo num banco de questões.
source("R/comum/gerador.R")
# Dificuldade P de uma questão sorteada: 0,2 / 0,8 / 1,0
# com probabilidades 0,3 / 0,3 / 0,4; mu = E P = 0,7.
vals <- c(0.2, 0.8, 1.0); prob <- c(0.3, 0.3, 0.4)
mu <- sum(vals * prob); vP <- sum(vals^2 * prob) - mu^2
eP <- mu - sum(vals^2 * prob)  # E[P(1 - P)]
cat(sprintf("mu = %.2f, Var P = %.3f, E[P(1-P)] = %.3f\n", mu, vP,
            eP))
n <- 500
cat(sprintf("n = %d questões; dp teórico do escore:\n", n))
for (m in c(1, 5, 25)) {
  cat(sprintf("  m = %2d respostas por questão: %.4f\n", m,
              sqrt(vP / n + eP / (n * m))))
}
cat(sprintf("  m = infinito:               %.4f\n", sqrt(vP / n)))
g <- gerador(2027)
R <- 1000
for (m in c(1, 5)) {
  s <- numeric(R)
  for (r in 1:R) {
    p <- vals[findInterval(g$unif(n), cumsum(prob)) + 1]
    acertos <- matrix(g$unif(n * m), n, m, byrow = TRUE) < p
    s[r] <- mean(acertos)
  }
  cat(sprintf("Simulação m = %d: média %.4f, dp %.4f\n", m, mean(s),
              sd(s)))
}
cat(sprintf("Hoeffding (m = 1, delta = 0,05): raio %.4f\n",
            sqrt(log(2 / 0.05) / (2 * n))))
