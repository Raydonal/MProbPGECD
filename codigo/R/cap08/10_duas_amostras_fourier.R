# Cap. 8: Teste de duas amostras com atributos de Fourier.
source("R/comum/gerador.R")
g <- gerador(2027)
n <- 1000; D <- 200; B <- 500; gam <- 2
x <- g$normal(n)                       # N(0, 1)
u <- g$unif(n) - 0.5                   # Laplace com variância 1
y <- -sign(u) * log(1 - 2 * abs(u)) / sqrt(2)
x2 <- g$normal(n)                      # outra amostra N(0, 1)
w <- gam * g$normal(D)                 # frequências ~ N(0, gam^2)
b <- 2 * pi * g$unif(D)                # fases ~ U(0, 2 pi)

# z(v) = raiz(2/D) cos(w v + b): uma linha por ponto
feat <- function(v)
  sqrt(2 / D) * cos(outer(v, w) + rep(b, each = length(v)))

# MMD^2 (estatística V) com o núcleo exp(-gam^2 d^2 / 2)
mmd2 <- function(a, cc) {
  k <- function(p, q) exp(-gam^2 * outer(p, q, "-")^2 / 2)
  mean(k(a, a)) + mean(k(cc, cc)) - 2 * mean(k(a, cc))
}
est <- function(z, idx) {
  d <- colMeans(z[idx[1:n], ]) - colMeans(z[idx[(n + 1):(2 * n)], ])
  sum(d^2)
}
teste <- function(a, cc, nome) {
  z <- feat(c(a, cc))
  obs <- est(z, 1:(2 * n))
  maior <- 0
  for (r in 1:B)
    maior <- maior + (est(z, order(g$unif(2 * n))) >= obs)
  cat(sprintf("%s: média %7.4f, variância %6.4f\n", nome, mean(cc),
              var(cc)))
  cat(sprintf("  MMD^2 exato = %.5f, com atributos = %.5f\n",
              mmd2(a, cc), obs))
  cat(sprintf("  valor-p (%d permutações) = %.4f\n", B,
              (maior + 1) / (B + 1)))
}

cat(sprintf("n = %d por amostra, D = %d atributos, gama = %.1f\n",
            n, D, gam))
cat(sprintf("Amostra X ~ N(0,1): média %7.4f, variância %6.4f\n",
            mean(x), var(x)))
teste(x, y, "Y ~ Laplace")
teste(x, x2, "Y ~ N(0,1) ")
