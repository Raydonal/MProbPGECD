# Cap. 9: Previsão ótima: E[Y|X] contra outros previsores.
source("R/comum/gerador.R")
# Y = sen(2 pi X) + 0.5 e,  X ~ U(0,1): E[Y|X] = sen(2 pi X)
g <- gerador(2027)
n <- 2000; sigma <- 0.5
x <- g$unif(2 * n)
e <- g$normal(2 * n)
m <- sin(2 * pi * x)
y <- m + sigma * e
i <- 1:n; v <- (n + 1):(2 * n)
xt <- x[i]; yt <- y[i]; xv <- x[v]; yv <- y[v]; mv <- m[v]
eqm <- function(prev) mean((yv - prev)^2)

b <- mean((xt - mean(xt)) * (yt - mean(yt))) / mean((xt - mean(xt))^2)
a <- mean(yt) - b * mean(xt)
cat(sprintf("EQM no conjunto de teste (n = %d):\n", n))
cat(sprintf("  constante (média)   : %.4f\n", eqm(rep(mean(yt), n))))
cat(sprintf("  reta de MQ          : %.4f\n", eqm(a + b * xv)))
for (k in c(2, 5, 10, 20, 50, 200)) {
  ct <- floor(k * xt); cv <- floor(k * xv)
  soma <- sapply(0:(k - 1), function(j) sum(yt[ct == j]))
  cont <- tabulate(ct + 1, k)
  med <- ifelse(cont > 0, soma / pmax(cont, 1), mean(yt))
  cat(sprintf("  partição, k = %3d   : %.4f\n", k, eqm(med[cv + 1])))
}
cat(sprintf("  E[Y|X] verdadeira   : %.4f  (teoria %.2f)\n", eqm(mv),
            sigma^2))
