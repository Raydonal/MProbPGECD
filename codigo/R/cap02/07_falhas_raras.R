# Cap. 2: Falhas raras e Borel-Cantelli: o sistema estabiliza?
source("R/comum/gerador.R")

# Após cada correção, a chance de incidente grave no dia k cai como
# p_k = c / k^2 (modelo A) ou c / k (modelo B), com c = 0,5.
c0 <- 0.5; H <- 1000
k <- 1:H
pA <- c0 / k^2; pB <- c0 / k
# cota de Boole para P(algum incidente depois do dia m), modelo A
# cauda[m + 1] = soma_{k > m} p_k da série INFINITA
cauda <- c0 * pi^2 / 6 - c(0, cumsum(pA))
m <- which(cauda <= 0.01)[1] - 1         # dias 1..m ficam de fora
cat(sprintf("soma infinita c*pi^2/6 = %.4f\n", c0 * pi^2 / 6))
cat(sprintf("menor m com soma_(k>m) p_k <= 0,01: m = %d\n", m))
cat(sprintf("  (cota exata usada: %.5f)\n", cauda[m + 1]))
g <- gerador(2027)
M <- 1000
modelos <- list("A: c/k^2" = pA, "B: c/k" = pB)
for (nome in names(modelos)) {
  p <- modelos[[nome]]
  N <- numeric(M); tarde <- logical(M)
  for (j in 1:M) {
    x <- g$unif(H) < p
    N[j] <- sum(x)
    tarde[j] <- any(x[(m + 1):H])
  }
  cat(sprintf("modelo %s\n", nome))
  cat(sprintf("  média de incidentes em %d dias = %.3f\n", H,
              mean(N)))
  cat(sprintf("  freq(incidente após o dia %d)  = %.3f\n", m,
              mean(tarde)))
}
