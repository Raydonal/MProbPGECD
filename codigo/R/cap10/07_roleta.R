# Cap. 10: A vantagem da casa na roleta europeia.
source("R/comum/gerador.R")
p <- 18 / 37                   # P(vermelho)
mu <- 1 / 37                   # lucro esperado da casa por aposta
cat(sprintf("lucro esperado da casa por ficha: 1/37 = %.5f\n", mu))
g <- gerador(2027)
N <- 1000000
verm <- g$unif(N) < p
lucro <- ifelse(verm, -1, 1)   # do ponto de vista da casa
S <- cumsum(lucro)
cat("\n      n   lucro S_n   S_n/n   S_n - n/37\n")
for (k in c(100, 1000, 10000, 100000, 1000000))
  cat(sprintf("%7d %11d %7.4f %+12.1f\n", as.integer(k),
              as.integer(S[k]), S[k] / k, S[k] - k * mu))

cat("\nP(casa perde após n fichas) = P(Bin(n, 18/37) > n/2)\n")
for (k in c(100, 1000, 10000, 100000, 1000000))
  cat(sprintf("n = %7d: %.3e\n", as.integer(k),
              pbinom(k %/% 2, k, p, lower.tail = FALSE)))

# Falácia do apostador: depois de 5 não-vermelhos seguidos
corr <- rle(!verm)                 # corridas de não-vermelho
# corrida de comprimento L >= 5: L - 4 giros "após >= 5"
# (L - 5 se a corrida vai até o fim da sequência)
L <- corr$lengths[corr$values]
fim <- cumsum(corr$lengths)[corr$values]
cont <- sum(pmax(L - 4, 0) - (L >= 5 & fim == N))
# o giro seguinte a cada corrida longa é vermelho (se existir)
verm_dep <- sum(L >= 5 & fim < N)
cat(sprintf("\nApós >= 5 não-vermelhos seguidos: %d giros,\n", cont))
cat(sprintf(paste0("freq. de vermelho no giro seguinte = %.4f",
                   " (18/37 = %.4f)\n"), verm_dep / cont, p))
