# Cap. 3: Confiabilidade de sistemas em série, paralelo e ponte.
source("R/comum/gerador.R")
p <- 0.9
cat(sprintf("Confiabilidade de cada componente: p = %.1f\n", p))
for (n in c(2, 5, 10)) {
  cat(sprintf("n = %2d: série = %.4f, paralelo = %.6f\n", n, p^n,
              1 - (1 - p)^n))
}
# Sistema da figura: (1 em paralelo com 2) em série com 3
r_sis <- (1 - (1 - p)^2) * p
cat(sprintf("\n(1 || 2) -- 3: R = %.4f\n", r_sis))
# Ponte: condicionar no componente central 5
r_com5 <- (1 - (1 - p)^2)^2
r_sem5 <- 1 - (1 - p^2)^2
r_ponte <- p * r_com5 + (1 - p) * r_sem5
cat(sprintf("Ponte: R(5 ok) = %.4f, R(5 falha) = %.4f\n", r_com5,
            r_sem5))
cat(sprintf("Ponte: R = %.5f\n", r_ponte))
# Monte Carlo da ponte com o gerador portátil
g <- gerador(2027)
R <- 50000
x <- matrix(g$unif(5 * R) < p, R, 5, byrow = TRUE)
c1 <- x[, 1]; c2 <- x[, 2]; c3 <- x[, 3]; c4 <- x[, 4]; c5 <- x[, 5]
# caminhos mínimos: 1-4, 2-3, 1-5-3, 2-5-4
ok <- (c1 & c4) | (c2 & c3) | (c1 & c5 & c3) | (c2 & c5 & c4)
cat(sprintf("Monte Carlo (%d réplicas): R = %.5f\n", R, mean(ok)))
