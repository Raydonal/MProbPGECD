# Cap. 1: Amostragem de aceitação: hipergeométrica e binomial.
N <- 200; n <- 20; c0 <- 1      # lote, amostra, aceitação: X <= c0
p_aceita_hip <- function(D) sum(dhyper(0:c0, D, N - D, n))
p_aceita_bin <- function(D) sum(dbinom(0:c0, n, D / N))

cat(sprintf("Lote N = %d, amostra n = %d, ", N, n),
    sprintf("aceita se defeituosos <= %d\n", c0), sep = "")
cat("  D  fração  P(aceita) hiperg.  binomial\n")
for (D in c(0, 2, 5, 10, 20, 30, 40))
  cat(sprintf("%3d %7.3f %17.4f %9.4f\n", D, D / N,
              p_aceita_hip(D), p_aceita_bin(D)))
D <- 0
while (p_aceita_hip(D) > 0.10) D <- D + 1
cat(sprintf("Menor D com P(aceita) <= 0,10: D = %d\n", D))
