# Cap. 14: Simpson causal: uma tabela, dois grafos, dois efeitos.
source("R/comum/gerador.R")
# Cálculo renal (Cap. 3): Z = 1 se cálculo pequeno; T = A ou B
nA <- c(87, 263); sA <- c(81, 192)     # (pequeno, grande)
nB <- c(270, 80); sB <- c(234, 55)
pA <- sA / nA; pB <- sB / nB           # P(Y = 1 | T, Z)
pz <- sum(nA[1], nB[1]) / 700          # P(Z = pequeno)
cat("Leitura 1: Z causa comum (T <- Z -> Y)\n")
dA <- pA[1] * pz + pA[2] * (1 - pz)
dB <- pB[1] * pz + pB[2] * (1 - pz)
cat(sprintf("P(Y=1 | do(A)) = %.4f ; P(Y=1 | do(B)) = %.4f\n",
            dA, dB))
cat("Leitura 2: Z mediador (T -> Z -> Y)\n")
oA <- sum(sA) / 350; oB <- sum(sB) / 350
cat(sprintf("P(Y=1 | do(A)) = %.4f ; P(Y=1 | do(B)) = %.4f\n",
            oA, oB))
# Simulação do modelo estrutural da leitura 1
g <- gerador(2027); n <- 10000
uz <- g$unif(n); ut <- g$unif(n); uy <- g$unif(n)
z <- ifelse(uz < pz, 1, 2)                        # 1 = pequeno
eA <- nA / (nA + nB)                              # P(T = A | Z)
tA <- ut < eA[z]
py <- function(a, z) {
  a <- rep(a, length.out = length(z))
  ifelse(a, pA[z], pB[z])
}
y <- uy < py(tA, z)
ing <- mean(y[tA]) - mean(y[!tA])
aj <- 0
for (k in 1:2) {
  dk <- mean(y[tA & z == k]) - mean(y[!tA & z == k])
  aj <- aj + dk * mean(z == k)
}
yA <- uy < py(TRUE, z); yB <- uy < py(FALSE, z)   # intervenções
cat(sprintf("\nSimulação (n = %d) da leitura 1\n", n))
cat(sprintf("Diferença ingênua P(Y|A) - P(Y|B)   : %7.4f\n", ing))
cat(sprintf("Diferença ajustada (porta dos fundos): %7.4f\n", aj))
cat(sprintf("Efeito causal simulado (do)          : %7.4f\n",
            mean(yA) - mean(yB)))
cat(sprintf("Efeito causal exato                  : %7.4f\n",
            dA - dB))
