# Cap. 2: Quando um modelo de linguagem para de escrever.
source("R/comum/gerador.R")

R <- 2000; H <- 200
tt <- 1:H
modelos <- list(
  "A: q_t = 0,1" = rep(0.1, H),
  "B: q_t = 1/(t+1)" = 1 / (tt + 1),
  "C: q_t = 1/(t+1)^2" = 1 / (tt + 1)^2)
teoria <- list(
  "A: q_t = 0,1" = function(n) 0.9^n,
  "B: q_t = 1/(t+1)" = function(n) 1 / (n + 1),
  "C: q_t = 1/(t+1)^2" = function(n) (n + 2) / (2 * (n + 1)))
g <- gerador(2027)
u <- matrix(g$unif(R * H), R, H, byrow = TRUE)
cat(sprintf("%d textos simulados, horizonte de %d símbolos\n", R, H))
cat("(os mesmos números uniformes para os três modelos)\n")
for (nome in names(modelos)) {
  para <- sweep(u, 2, modelos[[nome]], "<")
  T <- apply(para, 1, function(l) if (any(l)) which(l)[1] else H + 1)
  cat(sprintf("\nModelo %s\n", nome))
  for (n in c(10, 50, 200)) {
    cat(sprintf("  P(T > %3d): simulado = %.4f, teoria = %.4f\n",
                n, mean(T > n), teoria[[nome]](n)))
  }
}
cat("\nLimites de P(T > n): A -> 0, B -> 0, C -> 0,5\n")
cat("Modelo B: P(T = n) = 1/(n(n+1)), média de T infinita\n")
cat("Só os 3 mais prováveis em A (fim: 0,1 < 0,3): q_t = 0,\n")
cat("  P(T = infinito) = 1\n")
