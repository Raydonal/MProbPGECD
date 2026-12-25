# Cap. 5: A normal como limite e as distribuições amostrais.
source("R/comum/gerador.R")
Phi <- function(z) pnorm(z)

# de Moivre-Laplace: X ~ Bin(100; 0,5), P(45 <= X <= 55)
n <- 100; p <- 0.5
f <- numeric(n + 1); f[1] <- (1 - p)^n
for (k in 0:(n - 1))
  f[k + 2] <- f[k + 1] * (n - k) / (k + 1) * p / (1 - p)
mu <- n * p; dp <- sqrt(n * p * (1 - p))
cat("X ~ Bin(100; 0,5): P(45 <= X <= 55)\n")
cat(sprintf("exata                     %.4f\n", sum(f[46:56])))
cat(sprintf("normal sem correcao       %.4f\n",
            Phi((55 - mu) / dp) - Phi((45 - mu) / dp)))
cat(sprintf("normal com correcao (0,5) %.4f\n",
            Phi((55.5 - mu) / dp) - Phi((44.5 - mu) / dp)))

# Gosset: amostras pequenas (n = 5) de uma normal
g <- gerador(2027)
B <- 20000; m <- 5
z <- matrix(g$normal(B * m), B, m, byrow = TRUE)
xb <- rowMeans(z)
s2 <- apply(z, 1, var)
q <- (m - 1) * s2                       # deve ser qui-quadrado(4)
t <- xb / sqrt(s2 / m)                  # deve ser t(4)
cat(sprintf("\n%d amostras de tamanho 5 de N(0, 1)\n", B))
cat(sprintf("(n-1)S^2: media %.3f (teoria 4), var %.3f (teoria 8)\n",
            mean(q), var(q)))
cat(sprintf("P((n-1)S^2 > 9,488): %.4f (teoria 0,05)\n",
            mean(q > 9.488)))
cat(sprintf("P(|T| > 1,96):  %.4f (a normal diria 0,05)\n",
            mean(abs(t) > 1.96)))
cat(sprintf("P(|T| > 2,776): %.4f (teoria t(4): 0,05)\n",
            mean(abs(t) > 2.776)))
# razão de variâncias ~ F(4, 4)
r <- s2[1:(B / 2)] / s2[(B / 2 + 1):B]
cat(sprintf("P(S1^2/S2^2 > 6,388): %.4f (teoria F(4,4): 0,05)\n",
            mean(r > 6.388)))
