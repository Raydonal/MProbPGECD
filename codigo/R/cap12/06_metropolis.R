# Cap. 12: Metropolis numa posteriori bimodal (modelo de Cauchy).
source("R/comum/gerador.R")
x <- c(-2.3, -1.6, 2.9, 3.4, 4.0)  # medições (sensor ruidoso)
lpost <- function(t) {  # log-posteriori (sem const.)
  s <- -t^2 / 50                             # priori N(0, 5^2)
  for (xi in x) s <- s - log1p((xi - t)^2)   # verossimilhança Cauchy
  s
}
# "verdade" numérica numa grade fina
h <- 0.001; grade <- seq(-10, 10, by = h)
dens <- exp(sapply(grade, lpost)); dens <- dens / sum(dens * h)
media_ex <- sum(grade * dens * h); ppos_ex <- sum(dens[grade > 0] * h)
cat(sprintf("Grade: E(theta | x) = %.3f ; P(theta > 0 | x) = %.3f\n",
            media_ex, ppos_ex))
g <- gerador(2027)
n <- 20000; queima <- 1000
cat(sprintf("\n%6s %10s %10s %14s\n", "passo", "aceita", "média",
            "P(theta > 0)"))
for (s in c(0.2, 2, 20)) {
  z <- g$normal(n); u <- g$unif(n)
  th <- numeric(n); atual <- -2; lp <- lpost(atual); ac <- 0
  for (t in 1:n) {
    prop <- atual + s * z[t]; lprop <- lpost(prop)
    if (log(u[t]) < lprop - lp) { atual <- prop; lp <- lprop
      ac <- ac + 1 }
    th[t] <- atual
  }
  th <- th[-(1:queima)]
  cat(sprintf("%6.1f %10.3f %10.3f %14.3f\n", s, ac / n, mean(th),
              mean(th > 0)))
}
