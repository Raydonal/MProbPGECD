# Cap. 8: Atributos aleatórios de Fourier para o núcleo gaussiano.
source("R/comum/gerador.R")
x <- c(0.3, -0.2); y <- x + c(0.6, 0.8)  # |x - y| = 1, sigma = 1
k <- exp(-sum((x - y)^2) / 2)
vf <- 1 + k^4 / 2 - k^2      # variância de um atributo com fase
vcs <- (1 + k^4) / 2 - k^2   # variância de um par (cos, sen)
cat(sprintf("k(x, y) = %.5f\n", k))
cat(sprintf("Var por atributo: fase %.4f; par cos-sen %.4f\n",
            vf, vcs))
g <- gerador(2027)
R <- 500
cat("  D   média(fase)  dp(fase) [teoria]   dp(cos-sen) [teoria]\n")
for (D in c(10, 100, 1000)) {
  kf <- numeric(R); kc <- numeric(R)
  for (r in 1:R) {
    W <- matriz_normal(g, D, 2)
    b <- 2 * pi * g$unif(D)
    kf[r] <- mean(2 * cos(W %*% x + b) * cos(W %*% y + b))
    W2 <- matriz_normal(g, D / 2, 2)
    kc[r] <- mean(cos(W2 %*% (x - y)))
  }
  cat(sprintf("%5d %10.4f %9.4f [%.4f] %11.4f [%.4f]\n", D,
              mean(kf), sd(kf), sqrt(vf / D), sd(kc),
              sqrt(2 * vcs / D)))
}
eps <- 0.05; dl <- 0.05; n <- 1000
cat(sprintf("Hoeffding, erro < %.2f em todos os pares de %d pontos\n",
            eps, n))
cat(sprintf("  com prob. >= %.2f: D >= %d\n", 1 - dl,
            as.integer(ceiling(8 * log(2 * n^2 / dl) / eps^2))))
