# Cap. 4: Seguro com franquia e limite: uma variável mista.
source("R/comum/gerador.R")
mu <- 8; s <- 1                    # log X ~ N(mu, s^2), X em R$
d <- 1000; L <- 15000              # franquia e indenização máxima
lev <- function(u) {               # E[min(X, u)] da lognormal
  z <- (log(u) - mu) / s
  exp(mu + s^2 / 2) * pnorm(z - s) + u * (1 - pnorm(z))
}
p0 <- pnorm((log(d) - mu) / s)
pL <- 1 - pnorm((log(d + L) - mu) / s)
ey <- lev(d + L) - lev(d)
n <- 20000
g <- gerador(2027)
x <- exp(mu + s * g$normal(n))
y <- pmin(pmax(x - d, 0), L)
cat("                     simulado    teórico\n")
cat(sprintf("P(Y = 0)            %9.4f  %9.4f\n", mean(y == 0), p0))
cat(sprintf("P(Y = L)            %9.4f  %9.4f\n", mean(y == L), pL))
cat(sprintf("P(0 < Y < L)        %9.4f  %9.4f\n",
            mean(y > 0 & y < L), 1 - p0 - pL))
cat(sprintf("E[X] (sem contrato) %9.2f  %9.2f\n", mean(x),
            exp(mu + s^2 / 2)))
cat(sprintf("E[Y] (indenização)  %9.2f  %9.2f\n", mean(y), ey))
