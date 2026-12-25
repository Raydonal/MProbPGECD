# Cap. 2: Borel-Cantelli e um aprendiz que só erra finitas vezes.
source("R/comum/gerador.R")

# Classe H de 101 limiares h_j(x) = 1{x >= j/100}; X ~ U(0,1) e
# Y = 1{X >= 0,37} (o limiar verdadeiro está em H). Risco do
# limiar j: R = |j/100 - 0,37|. A cada n o aprendiz sorteia um
# limiar consistente com os n primeiros dados. "Erro grave" em n:
# R > 0,05, isto é, |j - 37| > 5.
g <- gerador(2027)
M <- 200; N <- 500
grade <- (0:100) / 100
verdade <- grade[38]
grave <- matrix(FALSE, M, N)
for (m in 1:M) {
  L <- -Inf; U <- Inf
  for (n in 1:N) {
    v <- g$unif(2); x <- v[1]; u <- v[2]
    if (x >= verdade) U <- min(U, x) else L <- max(L, x)
    cons <- which(grade > L & grade <= U) - 1
    j <- cons[floor(u * length(cons)) + 1]
    grave[m, n] <- abs(j - 37) > 5
  }
}
cont <- rowSums(grave)
ult <- apply(grave, 1, function(r) if (any(r)) max(which(r)) else 0)
cat(sprintf("%d trajetórias de %d passos; |H| = 101, eps = 0,05\n",
            M, N))
cat(sprintf("média de erros graves por trajetória = %.2f\n",
            mean(cont)))
cat(sprintf("  cota soma_n 2*0,94^n = %.2f\n", 2 * 0.94 / 0.06))
cat(sprintf("maior instante de erro grave        = %d\n", max(ult)))
cat(sprintf("freq(erro grave após n = 100)       = %.3f\n",
            mean(ult > 100)))
cat(sprintf("  cota soma_(n>100) 2*0,94^n = %.4f\n",
            2 * 0.94^101 / 0.06))
for (n in c(5, 20, 50)) {
  cat(sprintf("P(erro grave em n = %2d): freq = %.3f, cota = %.3f\n",
              n, mean(grave[, n]), min(1, 2 * 0.94^n)))
}
