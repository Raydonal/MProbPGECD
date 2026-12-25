# Cap. 1: O problema de Monty Hall por simulação.
source("R/comum/gerador.R")
g <- gerador(2027)
R <- 10000
u <- matrix(g$unif(3 * R), R, 3, byrow = TRUE)
carro <- floor(3 * u[, 1])
escolha <- floor(3 * u[, 2])
# u[, 3] decide qual porta o apresentador abre quando há duas
# opções; não altera o resultado das estratégias, mas fica no
# código para o experimento ser fiel ao jogo.
fica <- mean(escolha == carro)
troca <- mean(escolha != carro)
cat(sprintf("%d jogos\n", R))
cat(sprintf("Vitórias ficando:  %.4f  (teoria 1/3)\n", fica))
cat(sprintf("Vitórias trocando: %.4f  (teoria 2/3)\n", troca))
for (n in c(10, 100, 1000))
  cat(sprintf("após %4d jogos, troca vence em %.3f\n", n,
              mean(escolha[1:n] != carro[1:n])))
