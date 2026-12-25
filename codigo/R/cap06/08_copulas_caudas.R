# Cap. 6: Cópulas, quedas conjuntas e risco de carteira.
source("R/comum/gerador.R")
tau <- 0.5                        # mesmo tau de Kendall nas três
rho <- sin(pi * tau / 2)          # gaussiana
thc <- 2 * tau / (1 - tau)        # Clayton
thg <- 1 / (1 - tau)              # Gumbel
cat(sprintf(paste0("tau = %.1f: rho = %.4f, theta_C = %.1f, ",
                   "theta_G = %.1f\n"),
            tau, rho, thc, thg))
c_gauss <- function(u) {
  a <- qnorm(u)
  f <- function(x) dnorm(x) * pnorm((a - rho * x) / sqrt(1 - rho^2))
  integrate(f, -Inf, a, abs.tol = 1e-13)$value
}
c_clayton <- function(u) (2 * u^(-thc) - 1)^(-1 / thc)
c_gumbel <- function(u) u^(2^(1 / thg))
u0 <- 0.01
cat(sprintf("\nP(as duas quedas abaixo do quantil %.2f) = C(u, u)\n",
            u0))
cs <- list(function(u) u * u, c_gauss, c_clayton, c_gumbel)
nomes <- c("independência", "gaussiana", "Clayton", "Gumbel")
for (i in 1:4) {
  v <- cs[[i]](u0)
  cat(sprintf("  %s C = %.6f   P(2a cai | 1a cai) = %.3f\n",
              formatC(nomes[i], width = -14), v, v / u0))
}
cat(sprintf("  lambda_L: Clayton %.4f, gaussiana 0, Gumbel 0\n",
            2^(-1 / thc)))
cat(sprintf("  lambda_U: Gumbel %.4f\n", 2 - 2^(1 / thg)))

# Simulação: retornos com marginais N(0,1) e as três cópulas
g <- gerador(2027)
n <- 100000
z <- matrix(g$normal(2 * n), ncol = 2, byrow = TRUE)
ga <- cbind(z[, 1], rho * z[, 1] + sqrt(1 - rho^2) * z[, 2])
w <- matrix(g$unif(2 * n), ncol = 2, byrow = TRUE)
vc <- (w[, 1]^(-thc) * (w[, 2]^(-thc / (1 + thc)) - 1) + 1)^(-1 / thc)
cl <- qnorm(cbind(w[, 1], vc))
a <- 1 / thg
k <- matrix(g$unif(4 * n), ncol = 4, byrow = TRUE)
th <- pi * k[, 1]; e0 <- -log(k[, 2])
s <- sin(a * th) / sin(th)^(1 / a) *
  (sin((1 - a) * th) / e0)^((1 - a) / a)
ug <- exp(-(-log(k[, 3:4]) / s)^a)
gu <- qnorm(ug)
q <- qnorm(u0)
cat(sprintf("\nSimulação, %d dias por cópula (retornos N(0,1))\n", n))
cat("  cópula       P(ambos < q01)  VaR99   ES99\n")
rs <- list(ga, cl, gu)
for (i in 1:3) {
  r <- rs[[i]]
  pj <- mean(r[, 1] < q & r[, 2] < q)
  perda <- -(r[, 1] + r[, 2]) / 2
  var <- unname(quantile(perda, 0.99))
  es <- mean(perda[perda >= var])
  cat(sprintf("  %s   %.5f        %.3f   %.3f\n",
              formatC(nomes[i + 1], width = -10), pj, var, es))
}
cat(sprintf("  VaR99 exato (gaussiana) = %.3f\n",
            qnorm(0.99) * sqrt((1 + rho) / 2)))
