# Cap. 5: Quantos gols terá a próxima partida do Bahia?
source("R/comum/gerador.R")
fp_poisson <- function(lam, kmax) {
  f <- numeric(kmax + 1); f[1] <- exp(-lam)
  for (k in 1:kmax) f[k + 1] <- f[k] * lam / k
  f
}

# Parte 1: modelo de Poisson para o jogo (taxas ilustrativas)
lc <- 1.5; lf <- 1.0         # gols esperados: Bahia (casa), visitante
pc <- fp_poisson(lc, 30); pf <- fp_poisson(lf, 30)
tot <- fp_poisson(lc + lf, 30)
cat("Total de gols ~ Poi(2,5)\n")
for (k in 0:6) cat(sprintf("P(total = %d) = %.4f\n", k, tot[k + 1]))
cat(sprintf("P(total >= 3) = %.4f\n", 1 - sum(tot[1:3])))
placar <- outer(pc, pf)                  # P(Bahia = i, visit. = j)
vit <- sum(placar[lower.tri(placar)])
emp <- sum(diag(placar))
cat(sprintf(paste0("\nP(vitoria) = %.4f  P(empate) = %.4f  ",
                   "P(derrota) = %.4f\n"),
            vit, emp, 1 - vit - emp))
mx <- max(placar)
for (i in 0:5) for (j in 0:5) {
  if (placar[i + 1, j + 1] > mx - 1e-12) {
    cat(sprintf("placar mais provavel: %d x %d (prob. %.4f)\n", i, j,
                placar[i + 1, j + 1]))
  }
}

# Parte 2: por que Poisson? Uma temporada de 380 jogos em que
# cada gol nasce de finalizações (eventos raros e heterogêneos)
g <- gerador(2027)
gols <- integer(380); somap2 <- numeric(380)
for (jogo in 1:380) {
  for (time in 1:2) {
    nch <- 8 + floor(10 * g$unif(1))          # 8 a 17 chutes
    q <- 0.02 + 0.24 * g$unif(nch)^2          # qualidade
    gols[jogo] <- gols[jogo] + sum(g$unif(nch) < q)
    somap2[jogo] <- somap2[jogo] + sum(q^2)
  }
}
m <- mean(gols)
cat(sprintf(paste0("\nTemporada simulada: 380 jogos, ",
                   "media = %.3f, var = %.3f\n"),
            m, var(gols)))
f <- fp_poisson(m, 7)
cat("  k  jogos  esperado Poi\n")
for (k in 0:6) {
  cat(sprintf("%3d %6d %9.1f\n", k, sum(gols == k), 380 * f[k + 1]))
}
cat(sprintf("7+ %6d %9.1f\n",
            sum(gols >= 7), 380 * (1 - sum(f[1:7]))))
cat(sprintf("cota de Le Cam media por jogo (soma p_i^2) = %.3f\n",
            mean(somap2)))
