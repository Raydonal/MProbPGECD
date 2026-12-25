# Cap. 9: Soma aleatória de sinistros e a variância total.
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
# N ~ Poi(3) sinistros por apólice; valores Exp com média 2 (R$ mil)
g <- gerador(2027)
R <- 20000; lam <- 3; mu <- 2
N <- as.vector(poisson(g$unif(R), lam))
valores <- -mu * log(g$unif(sum(N)))
S <- numeric(R)
S[N > 0] <- rowsum(valores, rep(seq_len(R), N))[, 1]

vS <- mean((S - mean(S))^2)
vE <- mean((mu * N - mu * mean(N))^2)
cat(sprintf("%d apólices, N ~ Poi(%.0f), valor médio %.0f\n", R,
            lam, mu))
cat(sprintf("E[S]          simulado %7.3f  teoria  6\n", mean(S)))
cat(sprintf("Var(S)        simulado %7.3f  teoria 24\n", vS))
cat(sprintf("Var(E[S|N])   simulado %7.3f  teoria 12\n", vE))
cat(sprintf("E[Var(S|N)]   simulado %7.3f  teoria 12\n", vS - vE))
cat(sprintf("P(S = 0)      simulado %7.4f  teoria %.4f\n",
            mean(S == 0), exp(-lam)))
cat(sprintf("Quantil 99%%   simulado %7.2f\n", quantile(S, 0.99)))
