# Cap. 10: A máquina de escrever e a massa que escapa.
source("R/comum/gerador.R")
g <- gerador(2027)
u <- g$unif(5)
cat("Máquina de escrever: Y_n = 1{U em I_n}, n = 2^m + i\n")
cat("Índices n (m = 6, ..., 10) com Y_n(omega) = 1:\n")
for (j in 1:5) {
  w <- u[j]
  picos <- sapply(6:10, function(m) 2^m + floor(w * 2^m))
  txt <- paste(sprintf("%5d", as.integer(picos)), collapse = " ")
  cat(sprintf("omega %d: U = %.4f  picos: %s\n", j, w, txt))
}
cat(sprintf("P(Y_n = 1) no bloco m: 2^-m; m = 10 -> %.5f\n", 2^-10))

cat("\nMassa que escapa: Z_n = n 1{U < 1/n}, E Z_n = 1\n")
cat("omega       U   último n com Z_n > 0\n")
for (j in 1:5) {
  ult <- ceiling(1 / u[j]) - 1
  cat(sprintf("%5d %7.4f %22d\n", j, u[j], as.integer(ult)))
}
