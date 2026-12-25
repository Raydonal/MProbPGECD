# Cap. 7: E(1/X) não é 1/E(X): a viagem de velocidade incerta.
source("R/comum/gerador.R")
# Viagem de d = 100 km com velocidade V ~ U(60, 120) km/h
d <- 100; a <- 60; b <- 120
ev <- (a + b) / 2
et <- d * log(b / a) / (b - a)
cat(sprintf("E(V) = %.0f km/h; d/E(V) = %.2f min\n", ev, 60 * d / ev))
cat(sprintf("E(d/V) exato    = %.2f min\n", 60 * et))
g <- gerador(2027)
v <- a + (b - a) * g$unif(100000)
cat(sprintf("E(d/V) simulado = %.2f min\n", 60 * mean(d / v)))
vh <- 1 / mean(1 / v)
cat(sprintf("Média aritmética das velocidades: %.2f km/h\n", mean(v)))
cat(sprintf("Média harmônica das velocidades:  %.2f km/h\n", vh))
cat(sprintf("E(V^2) - (E V)^2 = %.1f\n", mean(v^2) - mean(v)^2))
cat(sprintf("E log V = %.4f <= log E V = %.4f\n", mean(log(v)),
            log(mean(v))))
