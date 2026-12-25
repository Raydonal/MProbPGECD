# Cap. 8: Momentos não determinam a lognormal (exemplo de Heyde).
trapezio <- function(y, fy) {
  h <- y[2] - y[1]
  h * (sum(fy) - 0.5 * (fy[1] + fy[length(fy)]))
}
eps <- 0.5
y <- seq(-20, 25, length.out = 45001)
phi <- exp(-y^2 / 2) / sqrt(2 * pi)
cat("Momentos E(X^k): lognormal e lognormal perturbada (eps = 0,5)\n")
cat(" k     exato e^(k^2/2)      lognormal      perturbada\n")
for (k in 1:5) {
  a <- trapezio(y, exp(k * y) * phi)
  bb <- trapezio(y, exp(k * y) * phi * (1 + eps * sin(2 * pi * y)))
  cat(sprintf("%2d %18.4f %14.4f %15.4f\n", k, exp(k^2 / 2), a, bb))
}
cat("\nAs densidades diferem: em x = e^(1/4) (y = 1/4)\n")
f1 <- exp(-1 / 32) / sqrt(2 * pi) / exp(0.25)
cat(sprintf("  f(x) = %.4f   f_eps(x) = %.4f\n", f1, f1 * (1 + eps)))
cat("\nE(e^(0,1 X) ; X <= L) cresce sem limite (log10):\n")
t <- 0.1
for (L in c(50, 100, 200, 400, 800)) {
  yy <- seq(-20, log(L), length.out = 200001)
  ff <- exp(t * exp(yy) - yy^2 / 2) / sqrt(2 * pi)
  cat(sprintf("  L = %3d   log10 = %7.2f\n", L,
              log10(trapezio(yy, ff))))
}
