# Cap. 3: Independência dois a dois sem independência mútua.
source("R/comum/gerador.R")
# Duas moedas honestas; C = "as duas moedas coincidem"
om <- expand.grid(m1 = 0:1, m2 = 0:1)
A <- om$m1 == 1; B <- om$m2 == 1; C <- om$m1 == om$m2
P <- function(E) sum(E) / 4
cat("Cálculo exato\n")
cat(sprintf("P(A)=P(B)=P(C) = %.1f, %.1f, %.1f\n", P(A), P(B), P(C)))
cat(sprintf("P(AB) = %.2f, P(AC) = %.2f, P(BC) = %.2f\n",
            P(A & B), P(A & C), P(B & C)))
cat(sprintf("P(ABC) = %.2f  x  P(A)P(B)P(C) = %.3f\n",
            P(A & B & C), P(A) * P(B) * P(C)))
g <- gerador(2027)
R <- 40000
m <- matrix(g$unif(2 * R) < 0.5, R, 2, byrow = TRUE)
a <- m[, 1]; b <- m[, 2]; c <- a == b
cat(sprintf("\nSimulação com %d pares de lançamentos\n", R))
cat(sprintf("f(A) = %.4f, f(B) = %.4f, f(C) = %.4f\n",
            mean(a), mean(b), mean(c)))
cat(sprintf("f(AB) = %.4f, f(AC) = %.4f, f(BC) = %.4f\n",
            mean(a & b), mean(a & c), mean(b & c)))
cat(sprintf("f(ABC) = %.4f\n", mean(a & b & c)))
cat(sprintf("f(C | A e B) = %.4f\n", mean(c[a & b])))
