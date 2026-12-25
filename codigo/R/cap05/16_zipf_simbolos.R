# Cap. 5: Lei de Zipf nos símbolos de um texto.
source("R/comum/gerador.R")

V <- 50000; s <- 1
r <- 1:V
w <- r^(-s)
H <- sum(w)
p <- w / H
F <- cumsum(p)
F[V] <- 1
cat(sprintf("1. Zipf com V = %d tipos e expoente s = %.1f\n", V, s))
cat(sprintf("H_V = %.4f; cotas ln(V+1) = %.4f, 1 + ln V = %.4f\n",
            H, log(V + 1), 1 + log(V)))
for (m in c(10, 100, 1000, 10000)) {
  cat(sprintf("massa dos %5d tipos mais frequentes = %.4f\n",
              m, F[m]))
}

cat("\n2. Massa não vista esperada após M símbolos\n")
for (M in c(1e4, 1e5, 1e6)) {
  cat(sprintf("M = %7d: %.4f\n", M, sum(p * (1 - p)^M)))
}

cat("\n3. Corpus simulado (inversão), M = 100000\n")
M <- 100000
g <- gerador(2027)
x <- findInterval(g$unif(M), F, left.open = TRUE) + 1
cont <- tabulate(x, nbins = V)
vistos <- cont > 0
S1 <- sum(cont == 1)
cat(sprintf("tipos distintos = %d, vistos uma vez = %d\n",
            sum(vistos), S1))
cat(sprintf("massa não vista (exata) = %.4f\n", sum(p[!vistos])))
cat(sprintf("estimativa de Good-Turing S1/M = %.4f\n", S1 / M))
pos <- sort(cont[vistos], decreasing = TRUE)
k <- 1:100
b <- coef(lm(log(pos[1:100]) ~ log(k)))[2]
cat(sprintf("inclinação log-log (100 primeiros postos) = %.4f\n", b))
