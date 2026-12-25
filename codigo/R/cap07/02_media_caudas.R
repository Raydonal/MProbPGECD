# Cap. 7: Esperança como área: a fórmula das caudas.
source("R/comum/gerador.R")
# (a) Variável mista Y = min(U, 1/2): F(y) = y em [0, 1/2), salto 1/2
m <- 200000
t <- ((0:(m - 1)) + 0.5) * (0.5 / m)
area <- sum(1 - t) * (0.5 / m)
cat("(a) Y = min(U, 1/2), mista\n")
cat(sprintf("    integral de P(Y > t): %.6f   (exato 3/8 = 0.375)\n",
            area))
g <- gerador(2027)
u <- g$unif(100000)
y <- pmin(u, 0.5)
cat(sprintf("    média de 100000 simulações: %.4f\n", mean(y)))
# (b) X ~ N(1, 1): E X = int_0^inf (1-F) - int_{-inf}^0 F
h <- 1e-3
tp <- ((0:19999) + 0.5) * h
tn <- -((0:19999) + 0.5) * h
direita <- sum(pnorm(tp, 1, 1, lower.tail = FALSE)) * h
esquerda <- sum(pnorm(tn, 1, 1)) * h
cat("(b) X ~ N(1, 1)\n")
cat(sprintf("    área à direita  = %.6f\n", direita))
cat(sprintf("    área à esquerda = %.6f\n", esquerda))
cat(sprintf("    diferença       = %.6f\n", direita - esquerda))
# (c) Geométrica no {1,2,...}: E N = soma de P(N >= k)
p <- 0.2
cauda <- sum((1 - p)^((1:399) - 1))
cat(sprintf("(c) N ~ Geo(0,2): soma das caudas = %.6f = 1/p\n",
            cauda))
