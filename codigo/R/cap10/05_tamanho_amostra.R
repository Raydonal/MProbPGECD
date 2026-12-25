# Cap. 10: Quantos lançamentos? Chebyshev, Hoeffding e TCL.
eps <- 0.05; delta <- 0.01
n_cheb <- ceiling(1 / (4 * eps^2 * delta))
n_hoef <- ceiling(log(2 / delta) / (2 * eps^2))
n_tcl <- ceiling(qnorm(1 - delta / 2)^2 / (4 * eps^2))
cat(sprintf("eps = %g, delta = %g\n", eps, delta))
cat(sprintf("Chebyshev: n >= %d\n", as.integer(n_cheb)))
cat(sprintf("Hoeffding: n >= %d\n", as.integer(n_hoef)))
cat(sprintf("TCL (aprox.): n >= %d\n", as.integer(n_tcl)))

cat("\nP(|S_n/n - 1/2| >= eps) exata (binomial, p = 1/2)\n")
for (n in c(n_tcl, n_hoef, n_cheb)) {
  k <- 0:n
  fora <- abs(k - n / 2) >= n * eps - 1e-9
  cat(sprintf("n = %5d: %.2e\n", as.integer(n),
              sum(dbinom(k[fora], n, 0.5))))
}
