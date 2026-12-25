# Cap. 12: Pólya: o bêbado volta para casa? E o pássaro?
source("R/comum/gerador.R")
# p_d(2n) = P(S_2n = 0) no passeio simples em Z^d (d = 1, 2, 3)
u1 <- function(n) exp(lgamma(2 * n + 1) - 2 * lgamma(n + 1) -
                        2 * n * log(2))
p3 <- function(n) {  # soma sobre i + j + k = n
  j <- rep(0:n, each = n + 1); k <- rep(0:n, times = n + 1)
  ok <- j + k <= n; j <- j[ok]; k <- k[ok]
  lm <- lgamma(n + 1) - lgamma(j + 1) - lgamma(k + 1) -
    lgamma(n - j - k + 1) - n * log(3)
  u1(n) * sum(exp(2 * lm))
}
N <- 500
pd <- cbind(u1(1:N), u1(1:N)^2, sapply(1:N, p3))
cat("Número esperado de retornos à origem até o passo 2N\n")
cat(sprintf("%6s %10s %10s %10s\n", "2N", "d = 1", "d = 2", "d = 3"))
for (m in c(10, 100, 500))
  cat(sprintf("%6d %10.4f %10.4f %10.4f\n", 2 * m,
              colSums(pd[1:m, , drop = FALSE])[1],
              colSums(pd[1:m, , drop = FALSE])[2],
              colSums(pd[1:m, , drop = FALSE])[3]))
s3 <- sum(pd[, 3])
cat(sprintf("d = 3: 1 - 1/(1 + soma) = %.4f (limite: 0,3405)\n",
            1 - 1 / (1 + s3)))
# Simulação: fração de passeios que voltam à origem em 1000 passos
g <- gerador(2027)
W <- 1000; passos <- 1000
cat(sprintf(
  "\nFração que volta à origem em %d passos (%d passeios)\n",
            passos, W))
for (d in 1:3) {
  dir <- matrix(floor(2 * d * g$unif(W * passos)), W, passos,
                byrow = TRUE)                # 0..2d-1
  volta <- logical(W)
  for (w in 1:W) {
    eixo <- dir[w, ] %/% 2 + 1; sinal <- 2 * (dir[w, ] %% 2) - 1
    pos <- matrix(0, passos, d)
    for (a in 1:d) pos[, a] <- cumsum(sinal * (eixo == a))
    volta[w] <- any(rowSums(abs(pos)) == 0)
  }
  cat(sprintf("d = %d: %.3f\n", d, mean(volta)))
}
