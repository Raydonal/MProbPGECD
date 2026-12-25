# Cap. 13: Triângulos em G(n, c/n): limiar e limite de Poisson.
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
triangulos <- function(n, ar) {
  viz <- split(c(ar[, 2], ar[, 1]), factor(c(ar[, 1], ar[, 2]),
                                           levels = 0:(n - 1)))
  s <- 0
  for (i in seq_len(nrow(ar))) s <- s + sum(
    viz[[ar[i, 1] + 1]] %in% viz[[ar[i, 2] + 1]])
  s / 3
}
n <- 500; R <- 400
g <- gerador(2027)
cat(sprintf("n = %d, %d grafos por valor de c; p = c/n\n", n, R))
cat(sprintf("%4s %7s %s %7s %8s %8s\n", "c", "E T",
            format("média", width = 7, justify = "right"),
            "var.", "P(T=0)", "e^(-ET)"))
for (c in c(0.5, 1, 2, 3)) {
  p <- c / n
  t <- replicate(R, triangulos(n, gnp(n, p, g)))
  lam <- choose(n, 3) * p^3
  cat(sprintf("%4.1f %7.4f %7.4f %7.4f %8.4f %8.4f\n", c, lam,
              mean(t), var(t), mean(t == 0), exp(-lam)))
}
cat("Limite: T converge em distribuição para Poi(c^3/6)\n")
