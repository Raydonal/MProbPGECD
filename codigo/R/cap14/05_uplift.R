# Cap. 14: Modelos de aumento: a quem oferecer o cupom?
# Quatro segmentos; tau(x) = P(Y(1)=1|x) - P(Y(0)=1|x). Compara a
# política do modelo de resposta com a ótima, com custo c.
source("R/comum/gerador.R")
nomes <- c("certos", "persuadiveis", "perdidos", "nao perturbe")
w <- c(0.25, 0.25, 0.25, 0.25)
p0 <- c(0.60, 0.10, 0.02, 0.40)
p1 <- c(0.62, 0.30, 0.03, 0.32)
tau <- p1 - p0
cc <- 0.05
cat("segmento       P(Y(0)=1)  P(Y(1)=1)  tau(x)\n")
for (k in 1:4)
  cat(sprintf("%-13s  %9.2f  %9.2f  %+.2f\n", nomes[k], p0[k], p1[k],
              tau[k]))
cat(sprintf("ATE = %.4f\n", sum(w * tau)))
ganho <- function(S) sum(w[S] * (tau[S] - cc))
resp <- order(-p1)
upl <- which(tau > cc)
cat(sprintf("\nCusto do cupom c = %.2f. Ganho por cliente:\n", cc))
cat(sprintf("todos                      : %+.4f\n", ganho(1:4)))
cat(sprintf("2 melhores pela resposta   : %+.4f  (%s)\n",
            ganho(resp[1:2]),
            paste(nomes[resp[1:2]], collapse = ", ")))
cat(sprintf("tau(x) > c (aumento)       : %+.4f  (%s)\n",
            ganho(upl), paste(nomes[upl], collapse = ", ")))
# Teste A/B com n clientes, e = 1/2
g <- gerador(2027)
n <- 20000
u <- matrix(g$unif(3 * n), ncol = 3, byrow = TRUE)
x <- findInterval(u[, 1], cumsum(w)[1:3]) + 1
t <- as.numeric(u[, 2] < 0.5)
y <- as.numeric(u[, 3] < ifelse(t == 1, p1[x], p0[x]))
ys <- y * (t - 0.5) / 0.25                   # resultado transformado
cat(sprintf("\nTeste A/B, n = %d: estimativas de tau(x)\n", n))
cat("segmento       dif. medias (EP)    transformado   verdade\n")
vp <- function(v) mean((v - mean(v))^2)      # variância populacional
for (k in 1:4) {
  a <- y[x == k & t == 1]; b <- y[x == k & t == 0]
  d <- mean(a) - mean(b)
  ep <- sqrt(vp(a) / length(a) + vp(b) / length(b))
  cat(sprintf("%-13s  %+.4f (%.4f)     %+.4f       %+.2f\n",
              nomes[k], d, ep, mean(ys[x == k]), tau[k]))
}
