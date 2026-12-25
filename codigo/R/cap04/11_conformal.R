# Cap. 4: Predição conformal para um classificador.
source("R/comum/gerador.R")

K <- 4; alfa <- 0.1

amostra <- function(g, n) {
  # rótulos uniformes (1 a K) e probabilidades previstas (softmax)
  y <- floor(K * g$unif(n)) + 1
  z <- matriz_normal(g, n, K)
  z[cbind(1:n, y)] <- z[cbind(1:n, y)] + 2
  e <- exp(z)
  list(y = y, ph = e / rowSums(e))
}

limiar <- function(y, ph) {
  n <- length(y)
  s <- sort(1 - ph[cbind(1:n, y)])
  k <- ceiling((n + 1) * (1 - alfa))
  list(q = s[k], k = k)
}

g <- gerador(2027)
cal <- amostra(g, 500)
te <- amostra(g, 2000)
L <- limiar(cal$y, cal$ph)
cat("1. Calibração com n = 500, alfa = 0,1\n")
cat(sprintf("k = %d, garantia k/(n+1) = %.4f, limiar = %.4f\n",
            L$k, L$k / 501, L$q))
C <- (1 - te$ph) <= L$q
cob <- mean(C[cbind(1:2000, te$y)])
tam <- rowSums(C)
cat("2. Teste com 2000 exemplos\n")
cat(sprintf("acurácia do maior escore = %.4f\n",
            mean(max.col(te$ph, ties.method = "first") == te$y)))
cat(sprintf("cobertura do conjunto    = %.4f\n", cob))
cat(sprintf("tamanho médio            = %.4f\n", mean(tam)))
cat("tamanhos 0 a 4: ", paste(sprintf("%.4f", sapply(0:K,
    function(j) mean(tam == j))), collapse = " "), "\n", sep = "")

cat("\n3. Cobertura marginal: 2000 repetições, n = 50\n")
acertos <- 0
for (r in 1:2000) {
  a <- amostra(g, 51)
  L <- limiar(a$y[1:50], a$ph[1:50, , drop = FALSE])
  acertos <- acertos + ((1 - a$ph[51, a$y[51]]) <= L$q)
}
cat(sprintf("k = %d, garantia = %.4f, frequência = %.4f\n",
            L$k, L$k / 51, acertos / 2000))
