# Cap. 12: Lei do arco-seno: quanto tempo o líder fica na frente?
source("R/comum/gerador.R")
g <- gerador(2027)
R <- 4000; n2 <- 100  # 4000 jogos de 100 lances
X <- matrix(ifelse(g$unif(R * n2) < 0.5, 1, -1), R, n2, byrow = TRUE)
S <- t(apply(X, 1, cumsum))
Sant <- cbind(0, S[, -n2])                   # S_{k-1}
L <- rowSums(Sant + S > 0)  # lances com o jogo acima de 0
Fr <- L / n2
u <- function(k2) choose(k2, k2 / 2) / 2^k2  # P(S_{2k} = 0)
k <- 0:(n2 / 2)
pex <- u(2 * k) * u(n2 - 2 * k)              # P(L = 2k), exata
fx <- 2 * k / n2
arco <- function(x) 2 / pi * asin(sqrt(x))
cat("Fração de tempo positivo em", R, "jogos de", n2, "lances\n")
cat(sprintf("Média da fração                 : %.4f\n", mean(Fr)))
cat(sprintf("%-32s %8s %8s %8s\n", "evento", "simul.", "exata",
            "arcoseno"))
cat(sprintf("%-32s %8.4f %8.4f %8.4f\n", "F <= 0,1 ou F >= 0,9",
            mean(Fr <= 0.1 | Fr >= 0.9),
            sum(pex[fx <= 0.1 | fx >= 0.9]),
            1 - arco(0.9) + arco(0.1)))
cat(sprintf("%-32s %8.4f %8.4f %8.4f\n", "0,4 <= F <= 0,6",
            mean(Fr >= 0.4 & Fr <= 0.6),
            sum(pex[fx >= 0.4 & fx <= 0.6]), arco(0.6) - arco(0.4)))
cat(sprintf("%-32s %8.4f %8.4f %8s\n", "F = 0 ou F = 1 (nunca troca)",
            mean(Fr == 0 | Fr == 1), sum(pex[fx == 0 | fx == 1]),
            "-"))
