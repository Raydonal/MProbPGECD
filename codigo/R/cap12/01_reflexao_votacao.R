# Cap. 12: Princípio da reflexão e o problema da votação.
# Enumeramos TODAS as 2^10 trajetórias de 10 passos e conferimos
# as fórmulas obtidas pelo princípio da reflexão.
n <- 10
m <- 0:(2^n - 1)
bits <- t(sapply(m, function(x) as.integer(intToBits(x))[1:n]))
S <- t(apply(2 * bits - 1, 1, cumsum))       # S_1, ..., S_10
cat("Trajetórias de ", n, " passos: ", nrow(S), "\n", sep = "")
u10 <- choose(n, n / 2) / 2^n
cat(sprintf("P(S_10 = 0)                 = %.4f\n", u10))
nunca <- mean(apply(S != 0, 1, all))
cat(sprintf("P(S_1,...,S_10 todos != 0)  = %.4f\n", nunca))
positivo <- mean(apply(S > 0, 1, all))
cat(sprintf("P(S_1,...,S_10 todos > 0)   = %.4f\n", positivo))
# Máximo: P(M_10 >= 3) = 2 P(S_10 >= 4) (S_10 é par)
M <- apply(S, 1, max)
cat(sprintf("P(M_10 >= 3) enumerado      = %.4f\n", mean(M >= 3)))
cat(sprintf("2 P(S_10 >= 4) (reflexão)   = %.4f\n",
            2 * mean(S[, n] >= 4)))
# Votação: alfa = 6 votos para A, beta = 4 para B
alfa <- 6; beta <- 4; tot <- alfa + beta
ordens <- combn(tot, alfa)                   # posições dos votos de A
lider <- apply(ordens, 2, function(pos) {
  x <- rep(-1, tot); x[pos] <- 1; all(cumsum(x) > 0) })
cat("\nVotação com", alfa, "x", beta, "votos\n")
cat("Ordens de apuração: ", ncol(ordens), " ; A sempre na frente: ",
    sum(lider), "\n", sep = "")
cat(sprintf("Proporção = %.4f ; fórmula (a-b)/(a+b) = %.4f\n",
            mean(lider), (alfa - beta) / tot))
