# Cap. 10: Monte Carlo: uma opção e uma integral em dimensão 10.
source("R/comum/gerador.R")
# (a) Opção de compra europeia (Black-Scholes)
S0 <- 100; K <- 105; r <- 0.05; s <- 0.2; T <- 1
d1 <- (log(S0 / K) + (r + s^2 / 2) * T) / (s * sqrt(T))
d2 <- d1 - s * sqrt(T)
bs <- S0 * pnorm(d1) - K * exp(-r * T) * pnorm(d2)
g <- gerador(2027)
z <- g$normal(100000)
ST <- S0 * exp((r - s^2 / 2) * T + s * sqrt(T) * z)
pay <- exp(-r * T) * pmax(ST - K, 0)
cat(sprintf(paste0("(a) Opção de compra: preço exato ",
                   "(Black-Scholes) = %.4f\n"), bs))
cat("       n   estimativa    erro   erro-padrão\n")
for (n in c(100, 1000, 10000, 100000)) {
  m <- mean(pay[1:n]); ep <- sd(pay[1:n]) / sqrt(n)
  cat(sprintf("%8d %12.4f %+7.4f %13.4f\n", as.integer(n), m,
              m - bs, ep))
}

# (b) Integral em dimensão 10: f(x) = prod (pi/2) sen(pi x_j), I = 1
d <- 10
U <- matrix(g$unif(100000 * d), 100000, d, byrow = TRUE)
f <- apply(pi / 2 * sin(pi * U), 1, prod)
cat(sprintf("\n(b) Integral em [0,1]^%d: valor exato 1\n", d))
cat(sprintf("variância de f(U): (pi^2/8)^10 - 1 = %.3f\n",
            (pi^2 / 8)^d - 1))
cat("       n   estimativa    erro   erro-padrão\n")
for (n in c(100, 1000, 10000, 100000)) {
  m <- mean(f[1:n]); ep <- sd(f[1:n]) / sqrt(n)
  cat(sprintf("%8d %12.4f %+7.4f %13.4f\n", as.integer(n), m,
              m - 1, ep))
}
cat("Regra do ponto médio com m pontos por eixo (m^10 pontos):\n")
for (m in 2:4) {
  t <- ((0:(m - 1)) + 0.5) / m
  v <- mean(pi / 2 * sin(pi * t))^d
  cat(sprintf("m = %d: %8d pontos, valor = %.4f\n", m,
              as.integer(m^d), v))
}

# (c) Evento raro: n para erro relativo de 10% (um desvio-padrão)
cat("\n(c) Evento raro: n = (1 - p) / (p * 0,1^2)\n")
for (p in c(1e-1, 1e-2, 1e-3, 1e-4)) {
  n <- ceiling((1 - p) / (p * 0.1^2))
  cat(sprintf("p = %.0e: n = %9d\n", p, as.integer(n)))
}
