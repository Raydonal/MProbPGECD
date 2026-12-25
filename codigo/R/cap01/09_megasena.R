# Cap. 1: Mega-Sena: prêmios, apostas múltiplas e vizinhos.
T <- choose(60, 6)
cat(sprintf("Resultados possíveis: C(60,6) = %.0f\n", T))
cat(" k  apostas  sena (1 em)  quina (1 em)  quadra (1 em)\n")
for (k in c(6, 7, 8, 10, 12, 15)) {
  s <- choose(k, 6) / T
  q5 <- choose(k, 5) * choose(60 - k, 1) / T
  q4 <- choose(k, 4) * choose(60 - k, 2) / T
  cat(sprintf("%2d %8.0f %12.0f %13.1f %13.1f\n",
              k, choose(k, 6), 1 / s, 1 / q5, 1 / q4))
}

cat("\nAcertos de uma aposta simples (hipergeométrica)\n")
for (j in 0:6)
  cat(sprintf("j = %d: %.3e\n", j,
              choose(6, j) * choose(54, 6 - j) / T))

sorteios <- 2 * 52 * 50        # 2 por semana durante 50 anos
p <- 1 / T
cat(sprintf("\nP(ganhar ao menos uma vez em %d sorteios) = %.2e\n",
            sorteios, 1 - (1 - p)^sorteios))
sem <- choose(55, 6) / T
cat(sprintf("P(resultado sem dois números consecutivos) = %.4f\n",
            sem))
cat(sprintf("P(ao menos um par de consecutivos)         = %.4f\n",
            1 - sem))
