# Cap. 1: Contagem em ciência de dados (reamostragem, validação).
source("R/comum/gerador.R")

cat("1. Reamostragem: fração esperada de observações distintas\n")
cat("     n   P(fora da amostra)   fração distinta\n")
for (n in c(10, 100, 1000, 10000)) {
  q <- (1 - 1 / n)^n
  cat(sprintf("%6d %14.4f %17.4f\n", n, q, 1 - q))
}
cat(sprintf("limite 1 - 1/e = %.4f\n", 1 - exp(-1)))
g <- gerador(2027)
n <- 100; R <- 2000
idx <- matrix(floor(n * g$unif(R * n)), R, n, byrow = TRUE)
frac <- mean(apply(idx, 1, function(l) length(unique(l)) / n))
cat(sprintf("Simulação (%d reamostras, n = %d): %.4f\n", R, n, frac))

cat("\n2. Validação cruzada: N = 1000, 20 positivos, 10 lotes\n")
N <- 1000; Rp <- 20; K <- 10; m <- 100
S <- sapply(1:K, function(j) {
  if (m * j > N - Rp) return(0)
  choose(K, j) * exp(lchoose(N - Rp, m * j) - lchoose(N, m * j))
})
cat(sprintf("P(um lote fixo sem positivos) = %.4f\n", S[1] / K))
cat(sprintf("S1 = %.4f  S2 = %.4f  S3 = %.4f\n", S[1], S[2], S[3]))
uniao <- sum((-1)^(0:(K - 1)) * S)
cat(sprintf("Bonferroni: S1-S2 = %.4f, S1-S2+S3 = %.4f\n",
            S[1] - S[2], S[1] - S[2] + S[3]))
cat(sprintf("Exata: P(algum lote sem positivos) = %.4f\n", uniao))

cat("\n3. Deduplicação por resumos de b bits\n")
for (Nd in c(1e6, 1e7)) for (b in c(32, 64)) {
  pares <- choose(Nd, 2) / 2^b
  cat(sprintf("N = %.0e, b = %d: pares colididos em média = %.4g\n",
              Nd, b, pares))
}

cat("\n4. Vazamento: 10 pares duplicados, N = 1000, teste 200\n")
Nt <- 1000; nte <- 200; D <- 10
pp <- 2 * (Nt - nte) * nte / (Nt * (Nt - 1))
cat(sprintf("P(um par fixo separado) = %.4f\n", pp))
j <- 0:D
pnv <- sum(exp(lchoose(D, j) + lchoose(Nt - 2 * D, nte - 2 * j) -
               lchoose(Nt, nte)))
cat(sprintf("P(nenhum par separado) = %.4f\n", pnv))
cat(sprintf("Média de pares separados = %.4f\n", D * pp))

cat("\n5. Teste de permutação: n = 8 pares, acertos ao acaso\n")
desarranjos <- function(k)
  round(factorial(k) * sum((-1)^(0:k) / factorial(0:k)))
n <- 8
q <- sapply(0:n, function(k)
  choose(n, k) * desarranjos(n - k) / factorial(n))
for (k in 2:5)
  cat(sprintf("P(acertos >= %d) = %.4f\n", k,
              sum(q[(k + 1):(n + 1)])))

cat("\n6. Tamanho de amostra para |p_n - p| < eps com prob. 1-d\n")
eps <- 0.01; d <- 0.05
cat(sprintf("Bernoulli (Tchebychev): n >= %d\n",
            as.integer(ceiling(1 / (4 * eps^2 * d)))))
cat(sprintf("Hoeffding:              n >= %d\n",
            as.integer(ceiling(log(2 / d) / (2 * eps^2)))))

cat("\n7. Stirling: n! / [sqrt(2 pi n)(n/e)^n]\n")
for (n in c(1, 5, 10, 20)) {
  s <- sqrt(2 * pi * n) * (n / exp(1))^n
  cat(sprintf("n = %2d: razão = %.5f, exp(1/(12n)) = %.5f\n",
              n, factorial(n) / s, exp(1 / (12 * n))))
}
