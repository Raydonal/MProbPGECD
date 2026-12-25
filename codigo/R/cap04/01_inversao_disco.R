# Cap. 4: Simulando o tempo até a falha de um disco rígido.
source("R/comum/gerador.R")
# Modelo: T ~ Weibull(forma k, escala eta), F(t) = 1 - exp(-(t/eta)^k)
k <- 1.5; eta <- 10; n <- 10000
g <- gerador(2027)
u <- g$unif(n)
t <- eta * (-log(u))^(1 / k)   # inversão: 1 - U tem a mesma lei de U
cat("Primeiros 5 uniformes:", round(u[1:5], 4), "\n")
cat("Tempos (anos)        :", round(t[1:5], 3), "\n")
cat(sprintf("\nMédia simulada  = %.3f anos\n", mean(t)))
cat(sprintf("Média teórica   = %.3f anos\n", eta * gamma(1 + 1 / k)))
med <- sort(t)[n / 2]
cat(sprintf("Mediana simulada= %.3f anos\n", med))
cat(sprintf("Mediana teórica = %.3f anos\n", eta * log(2)^(1 / k)))
for (s in c(1, 3, 5)) {
  teo <- 1 - exp(-(s / eta)^k)
  cat(sprintf("P(T <= %d): simulada = %.4f, teórica = %.4f\n",
              s, mean(t <= s), teo))
}
