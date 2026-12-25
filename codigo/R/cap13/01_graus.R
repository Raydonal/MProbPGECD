# Cap. 13: Graus no grafo de Erdős-Rényi: da binomial à Poisson.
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
n <- 2000; c <- 3; p <- c / n
g <- gerador(2027)
ar <- gnp(n, p, g)
grau <- tabulate(c(ar) + 1, n)
cat(sprintf("n = %d, p = c/n com c = %g: %d arestas\n", n, c,
            nrow(ar)))
cat(sprintf("Arestas esperadas: %.1f\n", n * (n - 1) / 2 * p))
cat(sprintf("Grau médio: %.4f (teórico %.4f)\n", mean(grau),
            (n - 1) * p))
cat(sprintf("%3s %11s %11s %9s\n", "k", "freq. obs.", "Bin(n-1,p)",
            "Poi(c)"))
kmax <- max(grau); k <- 0:kmax
obs <- tabulate(grau + 1, kmax + 1) / n
b <- dbinom(k, n - 1, p); po <- dpois(k, c)
for (i in 1:11) cat(sprintf("%3d %11.4f %11.4f %9.4f\n", k[i],
                            obs[i], b[i], po[i]))
dvt <- 0.5 * (sum(abs(obs - po)) + ppois(kmax, c, lower.tail = FALSE))
cat(sprintf("Grau máximo observado: %d\n", kmax))
cat(sprintf("VT(empírica, Poi(c)) = %.4f\n", dvt))
cat(sprintf("VT(Bin, Poi) até k = %d: %.5f (Le Cam: %.5f)\n", kmax,
            0.5 * sum(abs(b - po)), (n - 1) * p^2))
cat(sprintf("Isolados: %d (esperado %.2f)\n", sum(grau == 0),
            n * (1 - p)^(n - 1)))
