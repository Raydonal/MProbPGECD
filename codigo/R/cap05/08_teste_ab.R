# Cap. 5: Teste A/B com a distribuição beta.
# visitantes e conversões
nA <- 1000; sA <- 120; nB <- 1000; sB <- 145
aA <- 1 + sA; bA <- 1 + nA - sA                # priori Beta(1, 1)
aB <- 1 + sB; bB <- 1 + nB - sB
for (v in list(list("A", aA, bA), list("B", aB, bB))) {
  a <- v[[2]]; b <- v[[3]]
  cat(sprintf(paste0("%s: posteriori Beta(%d, %d), media %.4f, ",
                     "IC 95%% [%.4f; %.4f]\n"),
              v[[1]], a, b, a / (a + b), qbeta(0.025, a, b),
              qbeta(0.975, a, b)))
}

# P(pB > pA) = integral de f_B(x) F_A(x) dx (regra do trapézio)
x <- seq(0, 1, length.out = 20001)
h <- dbeta(x, aB, bB) * pbeta(x, aA, bA)
prob <- (sum(h) - 0.5 * (h[1] + h[20001])) * (x[2] - x[1])
cat(sprintf("\nP(pB > pA | dados) = %.4f\n", prob))

# Preditiva: conversões entre os próximos m = 200 visitantes de B
m <- 200
k <- 0:m
lc <- lchoose(m, k)
bb <- exp(lc + lbeta(k + aB, m - k + bB) - lbeta(aB, bB))
ph <- sB / nB
bi <- exp(lc + k * log(ph) + (m - k) * log(1 - ph))
for (v in list(list("beta-binomial", bb), list("binomial (p fixo)",
     bi))) {
  f <- v[[2]]
  mu <- sum(k * f)
  dp <- sqrt(sum((k - mu)^2 * f))
  cat(sprintf("%-18s media %6.2f  dp %5.2f  P(K >= 40) = %.4f\n",
              v[[1]],
              mu, dp, sum(f[41:201])))
}
