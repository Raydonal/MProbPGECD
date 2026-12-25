# Cap. 4: Sortear o próximo símbolo: inversão e núcleo.
source("R/comum/gerador.R")

p <- c(0.40, 0.25, 0.15, 0.10, 0.06, 0.04)
F <- cumsum(p)

inversao <- function(u, Fa) {
  # menor k com F[k] >= u; o número de comparações é k
  k <- 1
  while (Fa[k] < u) k <- k + 1
  k
}

R <- 10000
g <- gerador(2027)
u <- g$unif(R)
x <- sapply(u, inversao, Fa = F)
cat("1. Inversão discreta, 10000 sorteios\n")
cat("símbolo     ", paste(sprintf("%7d", 1:6), collapse = " "), "\n",
    sep = "")
cat("prob.       ", paste(sprintf("%7.4f", p), collapse = " "), "\n",
    sep = "")
freq <- sapply(1:6, function(k) mean(x == k))
cat("frequência  ", paste(sprintf("%7.4f", freq), collapse = " "),
    "\n", sep = "")
cat(sprintf("comparações médias = %.4f (teoria: %.4f)\n",
            mean(x), sum((1:6) * p)))

pn <- 0.75
kstar <- which(F >= pn)[1]
S <- F[kstar]
cat(sprintf("\n2. Núcleo com p = 0,75: k* = %d, S = %.2f\n",
            kstar, S))
xn <- sapply(S * u, inversao, Fa = F)
alvo <- p[1:kstar] / S
freqn <- sapply(1:kstar, function(k) mean(xn == k))
cat("alvo        ", paste(sprintf("%7.4f", alvo), collapse = " "),
    "\n", sep = "")
cat("frequência  ", paste(sprintf("%7.4f", freqn), collapse = " "),
    "\n", sep = "")
cat(sprintf("fora do núcleo: %.4f\n", mean(xn > kstar)))
