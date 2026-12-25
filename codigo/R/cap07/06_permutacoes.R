# Cap. 7: Método dos indicadores: permutações e grafos.
source("R/comum/gerador.R")
g <- gerador(2027)
n <- 52; R <- 20000
fixos <- numeric(R); ciclos <- numeric(R)
for (r in 1:R) {
  p <- 0:(n - 1)
  u <- g$unif(n - 1)
  t <- 0
  for (i in (n - 1):1) {
    t <- t + 1
    j <- floor(u[t] * (i + 1))
    tmp <- p[i + 1]; p[i + 1] <- p[j + 1]; p[j + 1] <- tmp
  }
  fixos[r] <- sum(p == 0:(n - 1))
  visto <- rep(FALSE, n); c0 <- 0
  for (i in 1:n) {
    if (!visto[i]) {
      c0 <- c0 + 1; j <- i
      while (!visto[j]) { visto[j] <- TRUE; j <- p[j] + 1 }
    }
  }
  ciclos[r] <- c0
}
vpop <- function(x) mean((x - mean(x))^2)
H <- sum(1 / (1:n)); H2 <- sum(1 / (1:n)^2)
cat(sprintf("Baralho embaralhado (n = %d), %d repetições\n", n, R))
cat(sprintf(paste0("Pontos fixos: média %.4f (teoria 1), ",
                   "var %.4f (teoria 1)\n"),
            mean(fixos), vpop(fixos)))
cat(sprintf("Ciclos: média %.4f (teoria H_n = %.4f)\n",
            mean(ciclos), H))
cat(sprintf("        var   %.4f (teoria %.4f)\n", vpop(ciclos),
            H - H2))
# Grafo aleatório G(n, p): triângulos e vértices isolados
m <- 30; q <- 0.1; Rg <- 2000
linhas <- rep(1:(m - 1), times = (m - 1):1)
colunas <- unlist(lapply(1:(m - 1), function(i) (i + 1):m))
tri <- numeric(Rg); iso <- numeric(Rg)
for (r in 1:Rg) {
  A <- matrix(0, m, m)
  A[cbind(linhas, colunas)] <- (g$unif(length(linhas)) < q) * 1
  A <- A + t(A)
  tri[r] <- sum(diag(A %*% A %*% A)) / 6
  iso[r] <- sum(rowSums(A) == 0)
}
cat(sprintf("\nG(%d, %.1f), %d grafos\n", m, q, Rg))
cat(sprintf("Triângulos: média %.3f (teoria %.3f)\n", mean(tri),
            choose(m, 3) * q^3))
cat(sprintf("Isolados:   média %.3f (teoria %.3f)\n", mean(iso),
            m * (1 - q)^(m - 1)))
