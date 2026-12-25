# Cap. 6: Um fluxo normalizante e a fórmula do Jacobiano.
source("R/comum/gerador.R")
cc <- 0.5; b <- 0.5
# T(z1, z2) = (z1, z2 exp(c z1) + b z1^2), det J_T = exp(c z1)
dens <- function(x1, x2, jac = TRUE) {
  z1 <- x1
  z2 <- (x2 - b * x1^2) * exp(-cc * x1)
  phi <- exp(-(z1^2 + z2^2) / 2) / (2 * pi)
  if (jac) phi * exp(-cc * x1) else phi
}
h <- 0.02
x1 <- seq(-8, 8 - h, by = h) + h / 2
x2 <- seq(-30, 70 - h, by = h) + h / 2
X1 <- matrix(x1, length(x1), length(x2))
X2 <- matrix(x2, length(x1), length(x2), byrow = TRUE)
f <- dens(X1, X2)
cat("Integral numérica da densidade (grade 0,02)\n")
cat(sprintf("  com o Jacobiano:  %.4f\n", sum(f) * h * h))
sem <- sum(dens(X1, X2, jac = FALSE)) * h * h
cat(sprintf(paste0("  sem o Jacobiano:  %.4f   ",
                   "(teoria: exp(c^2/2) = %.4f)\n"),
            sem, exp(cc^2 / 2)))
p_num <- sum(f[X1 > 1 & X2 > 1]) * h * h

g <- gerador(2027)
n <- 100000
z <- matrix(g$normal(2 * n), ncol = 2, byrow = TRUE)
y1 <- z[, 1]
y2 <- z[, 2] * exp(cc * z[, 1]) + b * z[, 1]^2
cat("\nP(X1 > 1, X2 > 1)\n")
cat(sprintf("  pela densidade (grade): %.4f\n", p_num))
cat(sprintf("  por simulação (%d):  %.4f\n", n,
            mean(y1 > 1 & y2 > 1)))
cat("\nAjuste da escala s em T_s(z) = (z1, s z2 e^(c z1) + b z1^2)\n")
cat("  (amostra gerada com s = 1): log-verossimilhança média\n")
cat("     s    com Jacobiano   sem Jacobiano\n")
for (s in c(0.5, 1, 2, 4)) {
  z2 <- (y2 - b * y1^2) * exp(-cc * y1) / s
  lz <- -log(2 * pi) - (y1^2 + z2^2) / 2
  lj <- lz - cc * y1 - log(s)
  cat(sprintf("  %4.1f      %8.4f       %8.4f\n", s, mean(lj),
              mean(lz)))
}
