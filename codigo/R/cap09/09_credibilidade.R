# Cap. 9: Prêmio de seguro por idade e por credibilidade.
source("R/comum/gerador.R")
# Poisson por inversão (lam escalar ou do tamanho de u)
poisson <- function(u, lam) {
  lam <- array(lam, dim(as.array(u)))
  p <- exp(-lam); F <- p
  N <- array(0L, dim(as.array(u)))
  for (k in 1:199) {
    ativo <- u > F
    if (!any(ativo)) break
    N <- N + ativo
    p <- p * lam / k
    F <- F + p
  }
  N
}
# Classes de idade (jovem, adulto, sênior) com pesos .2, .5, .3.
# Risco individual Theta | classe ~ Gama(2, beta), sinistros por
# ano N_t | Theta ~ Poi(Theta); custo médio de um sinistro R$ 10 mil.
g <- gerador(2027)
M <- 30000; alfa <- 2; custo <- 10000
betas <- c(10, 20, 16)
nomes <- c("jovem ", "adulto", "sênior")
uc <- g$unif(M)
cls <- (uc >= 0.2) + (uc >= 0.7)
beta <- betas[cls + 1]
ug <- matrix(g$unif(2 * M), M, 2, byrow = TRUE)
theta <- (-log(ug[, 1]) - log(ug[, 2])) / beta
N <- poisson(matrix(g$unif(4 * M), M, 4, byrow = TRUE),
             matrix(theta, M, 4))

cat(sprintf("%d motoristas; prêmio puro = R$ 10 mil x E[N]\n", M))
cat("classe   prop.  E[N|classe] sim.  teoria  prêmio teórico\n")
for (j in 0:2) {
  s <- cls == j
  cat(sprintf("%s %6.3f %17.4f %7.4f %9.0f\n", nomes[j + 1], mean(s),
              mean(N[s, ]), alfa / betas[j + 1],
              custo * alfa / betas[j + 1]))
}
mc <- alfa / beta
vb <- mean((mc - mean(mc))^2)
vt <- mean((theta - mean(theta))^2)
cat(sprintf("Fração da var. do risco explicada pela idade: %.3f\n",
            vb / vt))

S3 <- rowSums(N[, 1:3])
prev <- list("média geral" = rep(mean(N[, 4]), M),
             "média da classe" = mc,
             "só o histórico" = S3 / 3,
             "credibilidade" = (alfa + S3) / (beta + 3))
cat("EQM da previsão de N_4 (x 1000):\n")
for (nome in names(prev))
  cat(sprintf("  %s%s: %.2f\n", nome,
              strrep(" ", 16 - nchar(nome)),
              1000 * mean((N[, 4] - prev[[nome]])^2)))
cat("Jovens, por total de sinistros em 3 anos:\n")
cat("  S3  motoristas  E[N_4|S3] sim.  credib.  prêmio\n")
jov <- cls == 0
for (s in 0:2) {
  sel <- jov & (S3 == s)
  cr <- (alfa + s) / (10 + 3)
  cat(sprintf("%4d %11d %15.4f %8.4f %7.0f\n", s, sum(sel),
              mean(N[sel, 4]), cr, custo * cr))
}
