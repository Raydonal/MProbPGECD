# Cap. 13: A componente gigante de G(n, c/n).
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
# maior solução de r = 1 - exp(-c r) (sobrevivência do GW)
rho <- function(c) {
  if (c <= 1) return(0)
  r <- 1; for (i in 1:2000) r <- 1 - exp(-c * r)
  r
}
n <- 10000; R <- 10
g <- gerador(2027)
cat(sprintf("n = %d, %d grafos por valor de c; p = c/n\n", n, R))
cat(sprintf("%4s %7s %7s %7s %6s %5s %9s\n", "c", "rho(c)", "L1/n",
            "L2/n", "L1", "L2", "log(n)/I"))
for (c in c(0.5, 0.8, 1.2, 1.5, 2, 3)) {
  L <- matrix(0, 2, R)
  for (r in 1:R) {
    tam <- componentes(n, gnp(n, c / n, g)); L[, r] <- tam[1:2]
    if (c == 2 && r == 1) pequenas <- tam
  }
  ic <- c - 1 - log(c)
  cat(sprintf("%4.1f %7.4f %7.4f %7.4f %6.0f %5.1f %9.1f\n", c,
              rho(c), mean(L[1, ]) / n, mean(L[2, ]) / n,
              mean(L[1, ]), mean(L[2, ]), log(n) / ic))
}
c <- 2
cat(sprintf("c = %g, um grafo: fração de vértices em componentes\n",
            c))
cat("de tamanho k versus a lei de Borel do GW Poi(c)\n")
cat(sprintf("%3s %8s %8s\n", "k", "k N_k/n", "P(T=k)"))
k <- 1:6
o <- k * sapply(k, function(j) sum(pequenas == j)) / n
t <- exp(-c * k) * (c * k)^(k - 1) / factorial(k)
for (j in k) cat(sprintf("%3d %8.4f %8.4f\n", j, o[j], t[j]))
cat(sprintf("soma k <= 6: %.4f (Borel: %.4f; 1 - rho = %.4f)\n",
            sum(o), sum(t), 1 - rho(c)))
