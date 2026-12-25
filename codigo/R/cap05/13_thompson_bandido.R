# Cap. 5: Amostragem de Thompson com prioris beta.
source("R/comum/gerador.R")
p <- c(0.10, 0.12, 0.15)              # taxas verdadeiras (ocultas)
K <- length(p); T <- 3000
g <- gerador(2027)
a <- rep(1, K); b <- rep(1, K)        # prioris Beta(1, 1)
puxadas <- integer(K)
regret <- 0; conv <- 0
for (t in 1:T) {
  u <- g$unif(K + 1)
  theta <- qbeta(u[1:K], a, b)        # um sorteio de cada posteriori
  j <- which.max(theta)
  y <- as.integer(u[K + 1] < p[j])    # o visitante compra?
  a[j] <- a[j] + y
  b[j] <- b[j] + 1 - y
  puxadas[j] <- puxadas[j] + 1
  conv <- conv + y
  regret <- regret + max(p) - p[j]
  if (t %in% c(300, 1000, 3000))
    cat(sprintf("t = %4d: puxadas = [%s], arrependimento = %6.2f\n",
                t, paste(puxadas, collapse = ", "), regret))
}
cat(sprintf("\nconversoes (Thompson): %d\n", conv))
cat("media a posteriori: ",
    paste(sprintf("%.4f", a / (a + b)), collapse = ", "), "\n",
    sep = "")
eq <- T * max(p) - T / K * sum(p)
cat(sprintf("arrependimento da divisao igual: %.2f\n", eq))
# P(braço 3 é o melhor | dados), por integração numérica
x <- seq(0, 1, length.out = 20001)
h <- dbeta(x, a[3], b[3]) * pbeta(x, a[1], b[1]) *
  pbeta(x, a[2], b[2])
pm <- (sum(h) - 0.5 * (h[1] + h[20001])) * (x[2] - x[1])
cat(sprintf("P(versao 3 e a melhor | dados) = %.4f\n", pm))
