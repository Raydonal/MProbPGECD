# Cap. 5: Uma sequência de Bernoulli e suas filhas.
source("R/comum/gerador.R")
g <- gerador(2027)
p <- 0.3
s <- as.integer(g$unif(60000) < p)     # 60 mil ensaios Ber(0,3)

# Binomial: sucessos em blocos de n = 10 ensaios
n <- 10
x <- rowSums(matrix(s, ncol = n, byrow = TRUE))
cat(sprintf("Binomial(10; 0,3): %d blocos de 10 ensaios\n",
            length(x)))
cat("  k  freq.rel.  fp exata\n")
for (k in 0:7) {
  fp <- choose(n, k) * p^k * (1 - p)^(n - k)
  cat(sprintf("%3d %9.4f %9.4f\n", k, mean(x == k), fp))
}
cat(sprintf("media = %.3f (teoria 3)   var = %.3f (teoria 2,1)\n",
            mean(x), var(x)))

# Geométrica: ensaios até cada sucesso (contando o sucesso)
pos <- which(s == 1)
espera <- diff(c(0, pos))
cat(sprintf("\nGeometrica(0,3): %d esperas\n", length(espera)))
cat("  k  freq.rel.  fp exata\n")
for (k in 1:6) {
  cat(sprintf("%3d %9.4f %9.4f\n", k, mean(espera == k),
              (1 - p)^(k - 1) * p))
}
cat(sprintf("media = %.3f (teoria 1/p = 3,333)\n", mean(espera)))

# Binomial negativa: fracassos antes do 3o sucesso
r <- 3
m <- length(pos) %/% r
fim <- pos[seq(r, by = r, length.out = m)]
ini <- c(0, fim[-m])
y <- fim - ini - r
cat(sprintf("\nBN(3; 0,3): %d realizações (fracassos antes do 3o)\n",
            length(y)))
cat(sprintf("media = %.3f (teoria r(1-p)/p = 7)\n", mean(y)))
cat(sprintf("var   = %.3f (teoria r(1-p)/p^2 = 23,333)\n", var(y)))
