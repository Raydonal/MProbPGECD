# Cap. 1: Desarranjos e o sorteio do amigo secreto.
source("R/comum/gerador.R")
D <- numeric(21); D[1] <- 1; D[2] <- 0   # D[n + 1] guarda D_n
for (n in 2:20) D[n + 1] <- (n - 1) * (D[n] + D[n - 1])
cat(" n         D_n   P(algum tira a si mesmo)\n")
for (n in c(2, 3, 4, 5, 6, 8, 10))
  cat(sprintf("%2d %11.0f %14.6f\n", n, D[n + 1],
              1 - D[n + 1] / factorial(n)))
cat(sprintf("n = 20: P = %.6f\n", 1 - D[21] / factorial(20)))
cat(sprintf("Limite 1 - 1/e = %.6f\n", 1 - exp(-1)))

# Simulação do amigo secreto com n = 20 (Fisher-Yates)
g <- gerador(2027)
n <- 20; R <- 50000
refazer <- 0
pontos_fixos <- numeric(R)
for (r in 1:R) {
  p <- 1:n
  u <- g$unif(n - 1)
  t <- 1
  for (i in n:2) {
    j <- floor(u[t] * i) + 1
    tmp <- p[i]; p[i] <- p[j]; p[j] <- tmp
    t <- t + 1
  }
  f <- sum(p == 1:n)
  pontos_fixos[r] <- f
  refazer <- refazer + (f > 0)
}
cat(sprintf("\nSimulação: %d sorteios com n = %d\n", R, n))
cat(sprintf("Proporção com alguém tirando a si mesmo: %.4f\n",
            refazer / R))
cat(sprintf("Média de pessoas que tiram a si mesmas:  %.4f\n",
            mean(pontos_fixos)))
