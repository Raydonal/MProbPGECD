# Cap. 9: Incerteza epistêmica e aleatória pela variância total.
source("R/comum/gerador.R")
# Regressão bayesiana pela origem: y = theta x + e, e ~ N(0, 1),
# priori theta ~ N(0, 10^2), theta verdadeiro = 1,5.
# Previsão de um novo Y em x* = 2.
g <- gerador(2027)
x <- 3 * g$unif(1000)
y <- 1.5 * x + g$normal(1000)
xs <- 2
cat("     n  E[theta|y]  epist.  aleat.   total  % epist.",
    " total MC\n")
for (n in c(5, 20, 100, 1000)) {
  prec <- 1 / 100 + sum(x[1:n]^2)
  m <- sum(x[1:n] * y[1:n]) / prec
  s2 <- 1 / prec
  ep <- xs^2 * s2; al <- 1
  th <- m + sqrt(s2) * g$normal(20000)
  ynovo <- th * xs + g$normal(20000)
  vmc <- mean((ynovo - mean(ynovo))^2)
  cat(sprintf("%6d %11.4f %7.4f %7.4f %7.4f %8.1f %9.4f\n", n, m,
              ep, al, ep + al, 100 * ep / (ep + al), vmc))
}
