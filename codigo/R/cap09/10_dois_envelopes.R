# Cap. 9: O problema dos dois envelopes.
source("R/comum/gerador.R")
# Menor quantia A ~ Exp(média 100); envelopes com A e 2A.
g <- gerador(2027)
R <- 100000
u <- matrix(g$unif(3 * R), R, 3, byrow = TRUE)
A <- -100 * log(u[, 1])
obs <- ifelse(u[, 2] < 0.5, 2 * A, A)
outro <- 3 * A - obs
lim <- 400 * log(2)
T <- -100 * log(u[, 3])
cat(sprintf("%d jogos; limiar ótimo = %.1f\n", R, lim))
cat("Ganho médio de cada estratégia:\n")
cat(sprintf("  nunca trocar         : %7.2f\n", mean(obs)))
cat(sprintf("  sempre trocar        : %7.2f\n", mean(outro)))
cat(sprintf("  trocar se x < %.1f  : %7.2f\n", lim,
            mean(ifelse(obs < lim, outro, obs))))
cat(sprintf("  limiar aleatório     : %7.2f\n",
            mean(ifelse(obs < T, outro, obs))))
cat("Razão média outro/observado por faixa de x (ingênuo: 1,25):\n")
cortes <- c(0, 50, 100, 200, 400, Inf)
rot <- c("[  0,  50)", "[ 50, 100)", "[100, 200)", "[200, 400)",
         "[400, inf)")
for (j in 1:5) {
  s <- obs >= cortes[j] & obs < cortes[j + 1]
  cat(sprintf("  x em %s: %.3f  (n = %d)\n", rot[j],
              mean(outro[s] / obs[s]), sum(s)))
}
cat(sprintf("Global: E[outro - obs] = %.3f\n", mean(outro - obs)))
