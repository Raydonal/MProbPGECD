# Cap. 4: A variável de Cantor: contínua, mas sem densidade.
source("R/comum/gerador.R")
n <- 20000; m <- 30               # amostras, dígitos ternários
g <- gerador(2027)
b <- matrix(as.numeric(g$unif(n * m) < 0.5), n, m, byrow = TRUE)
x <- as.vector(b %*% (2 / 3^(1:m)))   # X = sum 2 B_i / 3^i
v <- as.vector(b %*% (1 / 2^(1:m)))   # F(X) = sum B_i / 2^i
vr <- function(z) mean((z - mean(z))^2)
cat(sprintf("P(X <= 1/4)        = %.4f (teórica 1/3)\n",
            mean(x <= 0.25)))
cat(sprintf("P(X <= 0.1)        = %.4f (teórica 1/5)\n",
            mean(x <= 0.1)))
cat(sprintf("P(1/3 < X < 2/3)   = %.4f (teórica 0)\n",
            mean(x > 1/3 & x < 2/3)))
cat(sprintf("Média de X         = %.4f (teórica 1/2)\n", mean(x)))
cat(sprintf("Variância de X     = %.4f (teórica 1/8)\n", vr(x)))
cat(sprintf("Média de F(X)      = %.4f (uniforme: 1/2)\n", mean(v)))
cat(sprintf("Variância de F(X)  = %.4f (uniforme: 0.0833)\n", vr(v)))
# Quantos pontos distintos caem em cada um dos 3^6 = 729 intervalos?
caixas <- unique(floor(x * 3^6))
cat(sprintf("Intervalos de tamanho 3^-6 visitados: %d",
            length(caixas)),
    "de 729 (2^6 = 64 possíveis)\n")
