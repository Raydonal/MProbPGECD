# Cap. 11: Comparar dois classificadores no mesmo teste.
source("R/comum/gerador.R")
# Lei conjunta dos acertos (C_A, C_B): p11, p10, p01, p00
p11 <- 0.82; p10 <- 0.06; p01 <- 0.03; p00 <- 0.09
aA <- p11 + p10; aB <- p11 + p01
delta <- p10 - p01; q <- p10 + p01
n <- 2000; z <- qnorm(0.975)
cat(sprintf("Acuracias: A = %.2f, B = %.2f, Delta = %.2f\n",
            aA, aB, delta))
cat(sprintf("Discordancia q = p10 + p01 = %.2f\n", q))
vD <- q - delta^2
vI <- aA * (1 - aA) + aB * (1 - aB)
cat(sprintf("Var(D) pareada = %.4f;  soma das variancias = %.4f\n",
            vD, vI))
sorteia <- function(g, m) {
  cc <- findInterval(g$unif(m), cumsum(c(p11, p10, p01)))
  sapply(0:3, function(k) sum(cc == k))
}
g <- gerador(2027)
k <- sorteia(g, n)
n11 <- k[1]; n10 <- k[2]; n01 <- k[3]; n00 <- k[4]
cat(sprintf("\nUm conjunto de teste com n = %d:\n", n))
cat(sprintf("n11 = %d, n10 = %d, n01 = %d, n00 = %d\n",
            n11, n10, n01, n00))
hA <- (n11 + n10) / n; hB <- (n11 + n01) / n
for (nm in c("A", "B")) {
  h <- if (nm == "A") hA else hB
  e <- z * sqrt(h * (1 - h) / n)
  cat(sprintf("acuracia %s = %.4f, IC 95%%: [%.4f; %.4f]\n",
              nm, h, h - e, h + e))
}
dh <- hA - hB
epI <- sqrt((hA * (1 - hA) + hB * (1 - hB)) / n)
epP <- sqrt(((n10 + n01) / n - dh^2) / n)
cat(sprintf("diferenca = %.4f\n", dh))
cat(sprintf("EP ingenuo (independencia) = %.4f, IC: [%.4f; %.4f]\n",
            epI, dh - z * epI, dh + z * epI))
cat(sprintf("EP pareado                 = %.4f, IC: [%.4f; %.4f]\n",
            epP, dh - z * epP, dh + z * epP))
zm <- (n10 - n01) / sqrt(n10 + n01)
pz <- 2 * pnorm(-abs(zm))
m <- n10 + n01
pex <- min(1, 2 * pbinom(max(n10, n01) - 1, m, 0.5,
                         lower.tail = FALSE))
cat(sprintf(paste0("McNemar: Z = %.3f, p (normal) = %.4f, ",
                   "p (exato) = %.4f\n"), zm, pz, pex))
# Cobertura dos dois intervalos em R conjuntos de teste
R <- 1000; cobI <- 0; cobP <- 0
for (r in 1:R) {
  k <- sorteia(g, n)
  xA <- (k[1] + k[2]) / n; xB <- (k[1] + k[3]) / n; df <- xA - xB
  eI <- sqrt((xA * (1 - xA) + xB * (1 - xB)) / n)
  eP <- sqrt(((k[2] + k[3]) / n - df^2) / n)
  cobI <- cobI + (abs(df - delta) <= z * eI)
  cobP <- cobP + (abs(df - delta) <= z * eP)
}
cat(sprintf(paste0("\nCobertura em %d conjuntos: ingenuo = %.3f, ",
                   "pareado = %.3f\n"), R, cobI / R, cobP / R))
# Tamanho do conjunto de teste para poder de 80%
zb <- qnorm(0.80)
nP <- ((z * sqrt(q) + zb * sqrt(vD)) / delta)^2
pb <- (aA + aB) / 2
nI <- ((z * sqrt(2 * pb * (1 - pb)) + zb * sqrt(vI)) / delta)^2
cat(sprintf("\nn para poder 80%% (pareado, McNemar)     = %d\n",
            ceiling(nP)))
cat(sprintf("n por conjunto (dois conjuntos indep.)  = %d\n",
            ceiling(nI)))
pod <- pnorm((z * sqrt(q) - sqrt(n) * delta) / sqrt(vD),
             lower.tail = FALSE)
cat(sprintf("poder do McNemar com n = %d: %.3f\n", n, pod))
nmar <- z^2 * aA * (1 - aA) / 0.01^2
cat(sprintf("n para margem de 1 ponto na acuracia de A = %d\n",
            ceiling(nmar)))
# Diferenca de 1 ponto com a mesma discordancia
d1 <- 0.01
n1 <- ((z * sqrt(q) + zb * sqrt(q - d1^2)) / d1)^2
cat(sprintf("n (pareado) para Delta = %.2f e q = %.2f: %d\n",
            d1, q, ceiling(n1)))
