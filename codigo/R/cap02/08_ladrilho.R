# Cap. 2: O jogo do ladrilho (franc-carreau) de Buffon.
source("R/comum/gerador.R")

# Moeda de raio r cai num piso de ladrilhos quadrados de lado l;
# o jogador ganha se a moeda não toca nenhuma junta.
l <- 30; r <- 5
g <- gerador(2027)
M <- 10000
cx <- l * g$unif(M)                # centro uniforme no ladrilho
cy <- l * g$unif(M)
dentro <- cx > r & cx < l - r & cy > r & cy < l - r
cat(sprintf("l = %.0f cm, r = %.0f cm\n", l, r))
cat(sprintf("simulação: %.4f\n", mean(dentro)))
cat(sprintf("teoria (l-2r)^2/l^2 = %.4f\n", (l - 2 * r)^2 / l^2))
# diâmetro que dá ao jogador 60% de chance
d60 <- l * (1 - sqrt(0.6))
cat(sprintf("diâmetro para P = 0,60: d = %.3f cm\n", d60))
