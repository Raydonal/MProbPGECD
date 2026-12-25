# Cap. 7: Markov, Cantelli, Chernoff e Hoeffding contra a cauda.
# X ~ Bin(100, 1/2): cotas para P(X >= a)
n <- 100; p <- 0.5
mu <- n * p; v <- n * p * (1 - p)
cat("P(X >= a), X ~ Bin(100, 1/2)\n")
cat("  a     exata    Markov  Cantelli  Chernoff Hoeffding\n")
for (a in c(55, 60, 70, 80, 90)) {
  exata <- pbinom(a - 1, n, p, lower.tail = FALSE)
  markov <- mu / a
  cheb <- v / (v + (a - mu)^2)
  x <- a / n
  kl <- x * log(x / p) + (1 - x) * log((1 - x) / (1 - p))
  chern <- exp(-n * kl)
  hoef <- exp(-2 * (a - mu)^2 / n)
  cat(sprintf("%3d %9.2e %9.2e %9.2e %9.2e %9.2e\n", a, exata, markov,
              cheb, chern, hoef))
}

# Eventos raros: Bernoulli(0,01), n = 10000, P(média >= p + eps)
n <- 10000; p <- 0.01; eps <- 0.005
t <- n * eps
exata <- pbinom(n * (p + eps) - 1, n, p, lower.tail = FALSE)
hoef <- exp(-2 * n * eps^2)
bern <- exp(-t^2 / (2 * (n * p * (1 - p) + t / 3)))
cat("\nBer(0,01), n = 10000: P(média >= 0,015)\n")
cat(sprintf("exata %.2e; Hoeffding %.3f; Bernstein %.2e\n",
            exata, hoef, bern))
