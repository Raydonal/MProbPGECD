# Cap. 12: Uma cadeia de Markov para o tempo em Salvador.
source("R/comum/gerador.R")
est <- c("sol", "nublado", "chuva")
P <- matrix(c(0.7, 0.2, 0.1,
              0.3, 0.4, 0.3,
              0.2, 0.3, 0.5), 3, byrow = TRUE,
            dimnames = list(est, est))
potencia <- function(P, n) {
  Q <- diag(nrow(P)); dimnames(Q) <- dimnames(P)
  for (i in seq_len(n))
  Q <- Q %*% P; Q }
cat("P^2 (previsão para depois de amanhã):\n")
print(round(potencia(P, 2), 4))
cat("\nP^10 (as linhas quase iguais):\n")
print(round(potencia(P, 10), 4))
# distribuição estacionária: pi (P - I) = 0 e soma(pi) = 1
A <- rbind(t(P - diag(3)), rep(1, 3))
pi_ <- qr.solve(A, c(0, 0, 0, 1))
cat("\nDistribuição estacionária pi:\n")
print(round(setNames(pi_, est), 4))
cat("Tempos médios de retorno 1/pi (dias):\n")
print(round(setNames(1 / pi_, est), 3))
# simulação de 20000 dias a partir do sol
g <- gerador(2027)
n <- 20000; u <- g$unif(n)
x <- integer(n + 1); x[1] <- 1
for (t in 1:n) x[t + 1] <- which(u[t] < cumsum(P[x[t], ]))[1]
freq <- tabulate(x[-1], 3) / n
cat("\nFrequências em", n, "dias simulados:\n")
print(round(setNames(freq, est), 4))
dias <- which(x == 3)
cat(sprintf("Intervalo médio entre dias de chuva: %.3f dias\n",
            mean(diff(dias))))
