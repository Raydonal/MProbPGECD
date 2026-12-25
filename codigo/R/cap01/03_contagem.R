# Cap. 1: Os quatro esquemas de amostragem e outras contagens.
quatro <- function(n, k)
  c(n^k, choose(n, k) * factorial(k), choose(n, k),
    choose(n + k - 1, k))

cat("Amostras de tamanho k de n objetos\n")
cat("  n  k  ord.c/rep  ord.s/rep  n-ord.s/rep  n-ord.c/rep\n")
for (nk in list(c(4, 2), c(10, 3), c(60, 6))) {
  v <- quatro(nk[1], nk[2])
  cat(sprintf("%3d%3d %10.0f %10.0f %12.0f %12.0f\n",
              nk[1], nk[2], v[1], v[2], v[3], v[4]))
}

# Conferência por força bruta (n = 4, k = 2)
G <- expand.grid(a = 0:3, b = 0:3)
bruta <- c(nrow(G), sum(G$a != G$b), sum(G$a < G$b),
           sum(G$a <= G$b))
cat("Força bruta (4, 2):", paste(bruta, collapse = " "))
cat("\n")

cat(sprintf("\nMega-Sena  C(60,6)  = %.0f\n", choose(60, 6)))
cat(sprintf("Lotofácil  C(25,15) = %.0f\n", choose(25, 15)))
cat(sprintf("Anagramas de PROBABILIDADE = 13!/(2!)^4 = %.0f\n",
            factorial(13) / factorial(2)^4))

cat("\nStirling: n! ~ sqrt(2 pi n) (n/e)^n\n")
for (n in c(5, 10, 20)) {
  st <- sqrt(2 * pi * n) * (n / exp(1))^n
  cat(sprintf("n = %2d  razão n!/Stirling = %.5f\n",
              n, factorial(n) / st))
}
