# Cap. 5: Softmax, temperatura e entropia.
p <- c(0.50, 0.20, 0.15, 0.10, 0.05)
z <- log(p)              # logitos (definidos a menos de constante)

softmax <- function(z, T) {
  a <- z / T
  e <- exp(a - max(a))
  e / sum(e)
}
entropia <- function(q) {
  q <- q[q > 0]
  -sum(q * log(q))
}

cat("Logitos z = log p, p = (0,50; 0,20; 0,15; 0,10; 0,05)\n")
cat("  tau     p1     p2     p3     p4     p5   H (nats)\n")
for (T in c(0.1, 0.25, 0.5, 1, 2, 4, 100)) {
  q <- softmax(z, T)
  cat(sprintf("%5.2f ", T),
      paste(sprintf("%6.4f", q), collapse = " "),
      sprintf(" %8.4f\n", entropia(q)), sep = "")
}
cat(sprintf("limites: H -> 0 (tau -> 0), H -> ln 5 = %.4f\n", log(5)))

cat("\nNúcleo com rho = 0,75 depois da temperatura\n")
for (T in c(0.5, 1, 2)) {
  q <- softmax(z, T)
  F <- cumsum(q)
  k <- which(F >= 0.75)[1]
  cat(sprintf("tau = %3.1f: k* = %d, massa do núcleo = %.4f\n",
              T, k, F[k]))
}
