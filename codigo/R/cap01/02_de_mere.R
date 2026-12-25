# Cap. 1: O problema do Cavaleiro de Méré.
source("R/comum/gerador.R")
p1 <- 1 - (5 / 6)^4
p2 <- 1 - (35 / 36)^24
cat(sprintf("P(ao menos um 6 em 4 lances)        = %.4f\n", p1))
cat(sprintf("P(ao menos um duplo 6 em 24 lances) = %.4f\n", p2))
n <- 1
while (1 - (35 / 36)^n < 0.5) n <- n + 1
cat(sprintf("Menor n com P(duplo 6) >= 1/2: n = %d\n", n))

# Simulação com o gerador portátil
g <- gerador(2027)
R <- 20000
d1 <- matrix(floor(6 * g$unif(4 * R)) + 1, R, 4, byrow = TRUE)
v1 <- mean(apply(d1 == 6, 1, any))
d2 <- matrix(floor(6 * g$unif(48 * R)) + 1, R, 48, byrow = TRUE)
impar <- seq(1, 47, by = 2)
duplo <- (d2[, impar] == 6) & (d2[, impar + 1] == 6)
v2 <- mean(apply(duplo, 1, any))
cat(sprintf("\nSimulação com %d rodadas de cada jogo\n", R))
cat(sprintf("Jogo 1 (um 6 em 4 lances):       %.4f\n", v1))
cat(sprintf("Jogo 2 (duplo 6 em 24 lances):   %.4f\n", v2))
