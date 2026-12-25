# Cap. 6: Box-Muller e o método polar.
source("R/comum/gerador.R")
g <- gerador(2027)
n <- 100000
u <- matrix(g$unif(2 * n), ncol = 2, byrow = TRUE)
r <- sqrt(-2 * log(u[, 1]))
z1 <- r * cos(2 * pi * u[, 2])
z2 <- r * sin(2 * pi * u[, 2])
dp <- function(z) sqrt(mean((z - mean(z))^2))
cat(sprintf("Box-Muller com %d pares\n", n))
cat(sprintf("  médias          = %7.4f %7.4f\n", mean(z1), mean(z2)))
cat(sprintf("  desvios-padrão  = %7.4f %7.4f\n", dp(z1), dp(z2)))
cat(sprintf("  correlação      = %7.4f\n", cor(z1, z2)))
cat(sprintf("  P(|Z1| <= 1)    = %.4f  (0,6827)\n",
            mean(abs(z1) <= 1)))
cat(sprintf("  P(|Z2| <= 1,96) = %.4f  (0,9500)\n",
            mean(abs(z2) <= 1.96)))
q <- z1^2 + z2^2
cat(sprintf("  P(Z1^2+Z2^2 > 4)= %.4f  (exp(-2) = %.4f)\n",
            mean(q > 4), exp(-2)))

# Método polar de Marsaglia: aceita pontos no disco unitário
v <- 2 * matrix(g$unif(2 * n), ncol = 2, byrow = TRUE) - 1
s <- rowSums(v^2)
ok <- (s < 1) & (s > 0)
fat <- sqrt(-2 * log(s[ok]) / s[ok])
w1 <- v[ok, 1] * fat
cat("\nMétodo polar\n")
cat(sprintf("  taxa de aceitação = %.4f  (pi/4 = %.4f)\n",
            mean(ok), pi / 4))
cat(sprintf("  P(|W1| <= 1)      = %.4f\n", mean(abs(w1) <= 1)))
