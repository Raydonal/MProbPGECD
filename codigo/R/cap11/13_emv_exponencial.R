# Cap. 11: Normalidade assintótica do EMV da taxa exponencial.
source("R/comum/gerador.R")
g <- gerador(2027)
lam <- 2; R <- 4000; z <- 1.959964
cat(sprintf("Exp(lambda = %g): EMV = 1/media, %d replicas\n", lam, R))
cat("Informacao de Fisher I(lambda) = 1/lambda^2 = 0.25\n")
cat("   n   media EMV  n*Var(EMV)  cob. Wald  cob. log\n")
for (n in c(10, 50, 400)) {
  x <- matrix(-log(g$unif(R * n)), R, n, byrow = TRUE) / lam
  est <- 1 / rowMeans(x)
  wald <- abs(est - lam) <= z * est / sqrt(n)
  lg <- abs(log(est) - log(lam)) <= z / sqrt(n)
  cat(sprintf("%4d   %9.3f  %10.3f  %9.3f  %8.3f\n", n, mean(est),
              n * var(est), mean(wald), mean(lg)))
}
cat("Limite: n*Var -> lambda^2 = 4, cobertura -> 0.95\n")
