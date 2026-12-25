# Cap. 13: Uma camada de troca de mensagens no modelo de blocos.
# Atributo x_v = mu*sigma_v + ruido N(0,1); a camada faz a média de
# x sobre o vértice e os vizinhos; classifica-se pelo sinal.
source("R/comum/gerador.R")
mu <- 1
k <- 0:79
erro_exato <- function(a, b) {
  ps <- dpois(k, a / 2); po <- dpois(k, b / 2)
  z <- mu * outer(k, k, function(s, o) (1 + s - o) / sqrt(1 + s + o))
  sum(outer(ps, po) * pnorm(-z))
}
cat(sprintf("Sem o grafo: erro = Phi(-mu) = %.4f\n", pnorm(-mu)))
cat("  a    b    erro com uma camada (limite esparso)\n")
for (ab in list(c(5, 1), c(8, 0), c(4, 2), c(3, 3), c(1, 5)))
  cat(sprintf("%3d  %3d    %.4f\n", ab[1], ab[2],
              erro_exato(ab[1], ab[2])))
# Homofilia mínima para a camada ajudar, com grau médio c = 3
lo <- 0; hi <- 1
for (it in 1:50) {
  m <- (lo + hi) / 2
  if (erro_exato(3 * (1 + m), 3 * (1 - m)) > pnorm(-mu)) lo <- m
  else hi <- m
}
cat(sprintf("c = 3: a camada ajuda se lambda = (a-b)/(a+b) > %.3f\n",
            hi))
# Simulação de um modelo de blocos com n = 2000
n <- 2000
sig <- ifelse(1:n <= n / 2, 1, -1)
iu <- rep(1:(n - 1), (n - 1):1)              # pares i < j, por linhas
ju <- unlist(lapply(1:(n - 1), function(i) (i + 1):n))
g <- gerador(2027)
for (ab in list(c(5, 1), c(1, 5))) {
  a <- ab[1]; b <- ab[2]
  u <- g$unif(length(iu))
  p <- ifelse(sig[iu] == sig[ju], a / n, b / n)
  e <- u < p
  i <- iu[e]; j <- ju[e]
  x <- mu * sig + g$normal(n)
  s <- x + vapply(split(c(x[j], x[i]), factor(c(i, j), levels = 1:n)),
                  sum, 0)
  d <- tabulate(c(i, j), n)
  h <- s / (1 + d)
  cat(sprintf(paste0("\nSimulacao a = %d, b = %d: %d arestas, ",
                     "grau medio %.3f\n"),
              a, b, sum(e), 2 * sum(e) / n))
  cat(sprintf("erro sem o grafo = %.4f, com uma camada = %.4f\n",
              mean(sign(x) != sig), mean(sign(h) != sig)))
}
