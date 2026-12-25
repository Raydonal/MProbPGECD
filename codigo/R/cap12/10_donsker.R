# Cap. 12: Do passeio aleatório ao movimento browniano (Donsker).
source("R/comum/gerador.R")
g <- gerador(2027)
R <- 2000; n <- 400  # 2000 passeios de 400 passos
X <- matrix(ifelse(g$unif(R * n) < 0.5, 1, -1), R, n, byrow = TRUE)
S <- t(apply(X, 1, cumsum))
M <- pmax(apply(S, 1, max), 0) / sqrt(n)     # máximo reescalado
W1 <- S[, n] / sqrt(n)                       # W_n(1)
cat(sprintf("%d passeios de %d passos, W_n(t) = S_[nt]/sqrt(n)\n",
            R, n))
cat(sprintf("Média e variância de W_n(1): %.4f e %.4f\n",
            mean(W1), var(W1)))
# P(max S_k >= 20) exata: P(S_n >= 20) + P(S_n > 20) (reflexão)
k <- 0:n; pk <- dbinom(k, n, 0.5); sk <- 2 * k - n
pex <- sum(pk[sk >= 20]) + sum(pk[sk > 20])
cat(sprintf("P(max W_n >= 1): simulada %.4f ; exata %.4f",
            mean(M >= 1), pex), "\n", sep = "")
cat(sprintf("  limite browniano 2(1 - Phi(1)) = %.4f\n",
            2 * (1 - pnorm(1))))
cat(sprintf("E(max W_n): simulada %.4f ; limite sqrt(2/pi) = %.4f\n",
            mean(M), sqrt(2 / pi)))
