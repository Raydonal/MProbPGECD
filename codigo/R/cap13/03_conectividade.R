# Cap. 13: Conectividade de G(n, p) perto de p = log(n)/n.
source("R/comum/gerador.R")
# G(n, p) por saltos geométricos (Batagelj-Brandes); vértices 0..n-1
gnp <- function(n, p, g) {
  cap <- ceiling(p * n * (n - 1) / 2 + 10 * sqrt(p * n * n) + 100)
  A <- integer(cap); B <- integer(cap); m <- 0
  lp <- log(1 - p); v <- 1; w <- -1
  while (v < n) {
    w <- w + 1 + floor(log(g$unif(1)) / lp)
    while (w >= v && v < n) { w <- w - v; v <- v + 1 }
    if (v < n) {
      m <- m + 1
      if (m > cap) { cap <- 2 * cap; length(A) <- cap
        length(B) <- cap }
      A[m] <- v; B[m] <- w
    }
  }
  cbind(A[seq_len(m)], B[seq_len(m)])
}
# tamanhos das componentes (união-busca)
componentes <- function(n, ar) {
  pai <- 1:n
  raiz <- function(x) {
    while (pai[x] != x) { pai[x] <<- pai[pai[x]]; x <- pai[x] }
    x
  }
  for (i in seq_len(nrow(ar))) {
    ra <- raiz(ar[i, 1] + 1); rb <- raiz(ar[i, 2] + 1)
    if (ra != rb) pai[ra] <- rb
  }
  r <- vapply(1:n, raiz, 1)
  sort(as.vector(table(r)), decreasing = TRUE)
}
n <- 500; R <- 200
g <- gerador(2027)
cat(sprintf("n = %d, %d grafos por valor de c; p = (log n + c)/n\n",
            n, R))
cat(sprintf("%3s %8s %8s %8s %6s %s %6s\n", "c", "P(con.)", "P(X=0)",
            "e^-e^-c", "E X", format("média X", width = 8,
            justify = "right"), "outros"))
for (c in c(-1, 0, 1, 2)) {
  p <- (log(n) + c) / n
  res <- replicate(R, {
    tam <- componentes(n, gnp(n, p, g)); x <- sum(tam == 1)
    c(length(tam) == 1, x == 0, x, length(tam) > 1 && x == 0)
  })
  cat(sprintf("%3.0f %8.3f %8.3f %8.3f %6.3f %8.3f %6d\n", c,
              mean(res[1, ]), mean(res[2, ]), exp(-exp(-c)),
              n * (1 - p)^(n - 1), mean(res[3, ]),
              as.integer(sum(res[4, ]))))
}
cat("outros: desconexos sem vértice isolado\n")
