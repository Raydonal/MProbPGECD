# Cap. 5: Sinistros de seguro: lognormal contra Pareto.
source("R/comum/gerador.R")
# lognormal: mediana 5 (R$ mil)
mu <- log(5); sig <- 1.2
a <- 1.5
xm <- 5 / 2^(1 / a)                      # Pareto: mesma mediana
cat(sprintf("Pareto: x_m = %.3f, alfa = %.1f\n", xm, a))
cat(sprintf("medias teoricas: lognormal %.2f, Pareto %.2f\n",
            exp(mu + sig^2 / 2), a * xm / (a - 1)))
cat("\nCaudas teoricas P(X > u)\n")
cat("     u    lognormal       Pareto\n")
for (u in c(20, 100, 1000, 10000)) {
  pl <- 1 - pnorm((log(u) - mu) / sig)
  pp <- (xm / u)^a
  cat(sprintf("%6d %12.3e %12.3e\n", u, pl, pp))
}

u <- 100
d2 <- (mu - log(u)) / sig
el <- exp(mu + sig^2 / 2) * pnorm(d2 + sig) - u * pnorm(d2)
ep <- xm^a * u^(1 - a) / (a - 1)
cat(sprintf(paste0("\nPremio puro do resseguro E[(X - 100)+]: ",
                   "lognormal %.3f, Pareto %.3f\n"),
            el, ep))

g <- gerador(2027)
n <- 10000
amostras <- list(lognormal = exp(mu + sig * g$normal(n)),
                 Pareto = xm * g$unif(n)^(-1 / a))
cat(sprintf("\n%d sinistros simulados de cada modelo\n", n))
for (nome in names(amostras)) {
  x <- amostras[[nome]]
  xs <- sort(x, decreasing = TRUE)
  top <- sum(xs[1:(n / 100)]) / sum(xs)
  cat(sprintf("%-9s mediana %5.2f  media %6.2f  maximo %8.1f\n", nome,
              median(x), mean(x), xs[1]))
  cat(sprintf(paste0("%-9s 1%% maiores = %4.1f%% do total; ",
                     "maior = %4.1f%%\n"),
              "", 100 * top, 100 * xs[1] / sum(xs)))
  me <- sapply(c(10, 50, 100), function(v) mean(x[x > v] - v))
  cat(sprintf(paste0("%-9s excesso medio e(u), u = 10, 50, 100: ",
                     "%.1f, %.1f, %.1f\n"),
              "", me[1], me[2], me[3]))
}
