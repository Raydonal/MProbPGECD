# Cap. 8: Dados, polinômios e os dados de Sicherman.
source("R/comum/gerador.R")

fgp <- function(faces) {
  # coeficientes (vezes 6) da FGP; posição 1 = potência 0
  c <- numeric(max(faces) + 1)
  for (f in faces) c[f + 1] <- c[f + 1] + 1
  c
}
produto <- function(a, b) {            # produto de polinômios
  r <- numeric(length(a) + length(b) - 1)
  for (i in seq_along(a)) {
    idx <- i:(i + length(b) - 1)
    r[idx] <- r[idx] + a[i] * b
  }
  r
}
comum <- fgp(1:6)
d1 <- fgp(c(1, 2, 2, 3, 3, 4))
d2 <- fgp(c(1, 3, 4, 5, 6, 8))
soma_c <- produto(comum, comum)
soma_s <- produto(d1, d2)
cat("Soma de dois dados: 36 x P(S = k)\n")
cat("  k  comuns  Sicherman\n")
for (k in 2:12)
  cat(sprintf("%3d %7.0f %10.0f\n", k, soma_c[k + 1], soma_s[k + 1]))
cat("Distribuições idênticas: ",
    ifelse(all(soma_c == soma_s), "True", "False"), "\n", sep = "")
tres <- produto(soma_c, comum)
cat(sprintf("Três dados: P(S = 10) = %.0f/216 = %.4f\n",
            tres[11], tres[11] / 216))

g <- gerador(2027)
R <- 20000
f1 <- c(1, 2, 2, 3, 3, 4)
f2 <- c(1, 3, 4, 5, 6, 8)
i1 <- floor(6 * g$unif(R)) + 1
i2 <- floor(6 * g$unif(R)) + 1
s <- f1[i1] + f2[i2]
cat(sprintf("\nSimulação (%d lances do par de Sicherman)\n", R))
cat(sprintf("freq(S = 7)  = %.4f  (exato %.4f)\n", mean(s == 7),
            6 / 36))
cat(sprintf("freq(S = 12) = %.4f  (exato %.4f)\n", mean(s == 12),
            1 / 36))
cat(sprintf("média de S   = %.4f  (exato 7)\n", mean(s)))
