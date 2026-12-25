# Cap. 4: Normal padrão por aceitação e rejeição, proposta de Laplace.
source("R/comum/gerador.R")
cc <- sqrt(2 * exp(1) / pi)
cat(sprintf("Constante c = sqrt(2e/pi) = %.4f;  1/c = %.4f\n", cc,
            1 / cc))
m <- 20000                         # número de propostas
g <- gerador(2027)
u <- matrix(g$unif(3 * m), m, 3, byrow = TRUE)
y <- -log(u[, 1])                  # |Y| ~ Exp(1)
y <- ifelse(u[, 2] < 0.5, -y, y)   # sinal aleatório: Y ~ Laplace
razao <- exp(-0.5 * (abs(y) - 1)^2)   # f(y) / (c g(y))
x <- y[u[, 3] <= razao]
cat(sprintf("Propostas = %d, aceitas = %d\n", m, length(x)))
cat(sprintf("Taxa de aceitação = %.4f\n", length(x) / m))
cat(sprintf("Média = %.4f, variância = %.4f\n", mean(x), var(x)))
cat(sprintf("P(|X| <= 1.96) estimada = %.4f (teórica 0.9500)\n",
            mean(abs(x) <= 1.96)))
