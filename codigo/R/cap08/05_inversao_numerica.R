# Cap. 8: Densidades e probabilidades pela fórmula de inversão.
trapezio <- function(t, ft) {
  h <- t[2] - t[1]
  h * (sum(ft) - 0.5 * (ft[1] + ft[length(ft)]))
}
w <- 0.6; mu <- 1.5; s <- 0.6
re_integrando <- function(t, x)
  exp(-s^2 * t^2 / 2) *
    (w * cos(t * (x + mu)) + (1 - w) * cos(t * (x - mu)))
dens <- function(x)
  (w * dnorm((x + mu) / s) + (1 - w) * dnorm((x - mu) / s)) / s

cat("Densidade da mistura por inversão truncada em |t| <= T\n")
cat("     x    T = 1    T = 2    T = 4    T = 8    exata\n")
for (x in c(-1.5, 0, 1.5)) {
  linha <- sprintf("%6.1f", x)
  for (T in c(1, 2, 4, 8)) {
    t <- seq(0, T, length.out = 8001)
    v <- trapezio(t, re_integrando(t, x)) / pi
    linha <- paste0(linha, sprintf(" %8.4f", v))
  }
  cat(linha, sprintf(" %8.4f\n", dens(x)), sep = "")
}
lam <- 2
t <- seq(0, pi, length.out = 2001)
cat("\nPoisson(2) por inversão na rede dos inteiros\n")
cat(" k   inversão     exata\n")
for (k in 0:5) {
  ft <- exp(lam * (cos(t) - 1)) * cos(lam * sin(t) - t * k)
  cat(sprintf("%2d %10.6f %9.6f\n", k, trapezio(t, ft) / pi,
              dpois(k, lam)))
}
