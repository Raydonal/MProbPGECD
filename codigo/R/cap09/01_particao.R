# Cap. 9: Esperança condicional em partições cada vez mais finas.
source("R/comum/gerador.R")
# Omega = [0, 1) com a medida de Lebesgue e X(w) = w^2.
# G_k: sigma-álgebra gerada pelos 2^k intervalos diádicos.
media_celula <- function(a, b) (a * a + a * b + b * b) / 3

cat("E[X | G_1] (exato):\n")
for (ab in list(c(0, 0.5), c(0.5, 1)))
  cat(sprintf("  w em [%.1f, %.1f): %.4f\n", ab[1], ab[2],
              media_celula(ab[1], ab[2])))

cat("Erro quadrático E[(X - E[X|G_k])^2]:\n")
for (k in 0:5) {
  m <- 2^k
  a <- (0:(m - 1)) / m
  b <- a + 1 / m
  cc <- media_celula(a, b)
  eqm <- sum((b^5 - a^5) / 5 - (b - a) * cc^2)
  cat(sprintf("  k = %d (%2d células): %.5f\n", k, m, eqm))
}

g <- gerador(2027)
w <- g$unif(20000)
x <- w^2
cel <- floor(4 * w)
cat("Monte Carlo (n = 20000), células de G_2:\n")
for (j in 0:3) {
  sim <- mean(x[cel == j])
  ex <- media_celula(j / 4, (j + 1) / 4)
  cat(sprintf("  célula %d: simulado %.4f  exato %.4f\n",
              j + 1, sim, ex))
}

ecg <- media_celula(cel / 4, (cel + 1) / 4)
A <- w < 0.5
cat("Propriedade definidora com A = [0, 1/2):\n")
cat(sprintf("  E[X 1_A]        = %.4f  (exato 0.0417)\n",
            mean(x * A)))
cat(sprintf("  E[E[X|G_2] 1_A] = %.4f\n", mean(ecg * A)))
