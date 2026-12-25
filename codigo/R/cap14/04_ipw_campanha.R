# Cap. 14: Campanha de marketing: ajuste, IPW e aleatorização.
source("R/comum/gerador.R")
px <- c(0.5, 0.3, 0.2)                # engajamento baixo, médio, alto
e <- c(0.2, 0.5, 0.8)                 # propensão P(T = 1 | X)
p0 <- c(0.05, 0.15, 0.30)             # P(Y(0) = 1 | X)
p1 <- c(0.10, 0.20, 0.40)             # P(Y(1) = 1 | X)
ate <- sum(px * (p1 - p0))
ing <- sum(px * e * p1) / sum(px * e) -
  sum(px * (1 - e) * p0) / sum(px * (1 - e))
v1 <- sum(px * (p1 / e + p0 / (1 - e))) - ate^2
cat(sprintf("Efeito médio (ATE) verdadeiro : %.4f\n", ate))
cat(sprintf("Limite da diferença ingênua   : %.4f\n", ing))
amostra <- function(g, n, aleat = FALSE) {
  ux <- g$unif(n); ut <- g$unif(n); uy <- g$unif(n)
  x <- 1 + (ux > px[1]) + (ux > px[1] + px[2])
  t <- if (aleat) ut < 0.5 else ut < e[x]
  y <- ifelse(t, uy < p1[x], uy < p0[x])
  list(x = x, t = t, y = y)
}
estima <- function(d) {
  x <- d$x; t <- d$t; y <- d$y
  ing <- mean(y[t]) - mean(y[!t])
  aj <- 0; eh <- numeric(length(x))
  for (k in 1:3) {
    a <- x == k
    aj <- aj + (mean(y[a & t]) - mean(y[a & !t])) * mean(a)
    eh[a] <- mean(t[a])
  }
  ht <- mean(t * y / e[x] - (1 - t) * y / (1 - e[x]))
  hte <- mean(t * y / eh - (1 - t) * y / (1 - eh))
  w1 <- t / e[x]; w0 <- (1 - t) / (1 - e[x])
  haj <- sum(w1 * y) / sum(w1) - sum(w0 * y) / sum(w0)
  c(ing = ing, aj = aj, ht = ht, hte = hte, haj = haj)
}
g <- gerador(2027)
r <- estima(amostra(g, 5000))
cat("\nUma amostra observacional (n = 5000)\n")
cat(sprintf("Diferença ingênua             : %.4f\n", r["ing"]))
cat(sprintf("Ajuste por estratos           : %.4f\n", r["aj"]))
cat(sprintf("IPW com e(x) conhecido        : %.4f\n", r["ht"]))
cat(sprintf("IPW com e(x) estimado         : %.4f\n", r["hte"]))
cat(sprintf("IPW normalizado (Hájek)       : %.4f\n", r["haj"]))
B <- 200; n <- 2000; M <- matrix(0, B, 3)
for (b in 1:B) M[b, ] <- estima(amostra(g, n))[c("ing", "aj", "ht")]
cat(sprintf("\n%d réplicas com n = %d: média (desvio-padrão)\n",
            B, n))
nm <- c("ingênuo", "ajuste ", "IPW    ")
for (j in 1:3) cat(sprintf("%s : %.4f (%.4f)\n", nm[j],
                           mean(M[, j]), sd(M[, j])))
cat(sprintf("DP teórico do IPW: %.4f\n", sqrt(v1 / n)))
ra <- amostra(g, 5000, aleat = TRUE)
cat(sprintf("\nExperimento aleatorizado (n = 5000): %.4f\n",
            mean(ra$y[ra$t]) - mean(ra$y[!ra$t])))
# Positividade quase violada: propensões (eps, 0.5, 1 - eps)
cat("\nDP teórico do IPW (n = 2000), propensões (eps; 0,5; 1-eps)\n")
for (ep in c(0.3, 0.1, 0.01)) {
  ee <- c(ep, 0.5, 1 - ep)
  v <- sum(px * (p1 / ee + p0 / (1 - ee))) - ate^2
  cat(sprintf("eps = %.2f : %.4f\n", ep, sqrt(v / 2000)))
}
