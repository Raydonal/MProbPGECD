# Cap. 3: A ruína do jogador na roleta.
source("R/comum/gerador.R")
p_vitoria <- function(i, N, p) {
  if (p == 0.5) return(i / N)
  rho <- (1 - p) / p
  (1 - rho^i) / (1 - rho^N)
}
duracao <- function(i, N, p) {
  if (p == 0.5) return(i * (N - i))
  q <- 1 - p
  i / (q - p) - N / (q - p) * p_vitoria(i, N, p)
}
p <- 18 / 37
cat(sprintf("Roleta europeia, aposta no vermelho: p = %.4f\n", p))
for (par in list(c(10, 20), c(50, 100), c(100, 200))) {
  i <- par[1]; N <- par[2]
  cat(sprintf(paste("i = %3d, N = %3d: P(atingir N) = %.4f,",
                    "duração média = %.1f\n"),
              i, N, p_vitoria(i, N, p), duracao(i, N, p)))
}
cat(sprintf("Jogo justo, i = 10, N = 20: %.4f\n",
            p_vitoria(10, 20, 0.5)))
g <- gerador(2027)
R <- 5000; i0 <- 10; N <- 20
vit <- 0; passos <- 0
for (k in 1:R) {
  x <- i0
  while (x > 0 && x < N) {
    x <- x + if (g$unif(1) < p) 1 else -1
    passos <- passos + 1
  }
  vit <- vit + (x == N)
}
cat(sprintf("\nSimulação (%d jogos, i = %d, N = %d):\n", R, i0, N))
cat(sprintf("P(atingir N) = %.4f, duração média = %.1f\n", vit / R,
            passos / R))
