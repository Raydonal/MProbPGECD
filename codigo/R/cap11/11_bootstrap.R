# Cap. 11: Bootstrap: a ideia em uma amostra assimétrica.
source("R/comum/gerador.R")
g <- gerador(2027)
n <- 40
x <- exp(g$normal(n))
cat(sprintf("Amostra LogN(0,1), n = %d: media %.3f,", n, mean(x)))
cat(sprintf(" mediana %.3f, DP %.3f\n", median(x), sd(x)))
cat(sprintf("EP da media pelo TCL: s/raiz(n) = %.3f\n",
            sd(x) / sqrt(n)))
B <- 2000
idx <- matrix(floor(n * g$unif(B * n)) + 1, B, n, byrow = TRUE)
xb <- matrix(x[idx], B, n)
mb <- rowMeans(xb)
medb <- apply(xb, 1, median)
cat(sprintf("Bootstrap (B = %d):\n", B))
cat(sprintf("  EP da media   = %.3f\n", sd(mb)))
cat(sprintf("  EP da mediana = %.3f\n", sd(medb)))
q <- sort(mb)
cat(sprintf("  IC percentil 95%% da media:   [%.3f; %.3f]\n",
            q[50], q[1950]))
q <- sort(medb)
cat(sprintf("  IC percentil 95%% da mediana: [%.3f; %.3f]\n",
            q[50], q[1950]))
ep <- sd(x) / sqrt(n)
cat(sprintf("  IC normal (TCL) da media:    [%.3f; %.3f]\n",
            mean(x) - 1.96 * ep, mean(x) + 1.96 * ep))
s0 <- sqrt(mean((mb - mean(mb))^2))
cat(sprintf("  Assimetria das medias bootstrap = %.3f\n",
            mean((mb - mean(mb))^3) / s0^3))
cat(sprintf("Verdade: media %.3f, mediana 1.000\n", exp(0.5)))
