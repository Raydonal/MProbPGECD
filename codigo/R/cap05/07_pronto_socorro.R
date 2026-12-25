# Cap. 5: Pronto-socorro: exponencial, Poisson e gama.
source("R/comum/gerador.R")
g <- gerador(2027)
# 6 pacientes/hora, 1000 horas
lam <- 6; H <- 1000
gaps <- -log(g$unif(7000)) / lam
t <- cumsum(gaps)
t <- t[t < H]
gaps <- gaps[seq_along(t)]
cat(sprintf("%d chegadas em %d horas\n", length(t), H))

# contagens por hora
N <- tabulate(floor(t) + 1, nbins = H)
cat(sprintf("contagem por hora: media = %.3f, var = %.3f\n", mean(N),
            var(N)))
f <- numeric(30); f[1] <- exp(-lam)
for (k in 1:29) f[k + 1] <- f[k] * lam / k
cat(sprintf("P(N > 10): simulada %.4f  Poisson %.4f\n", mean(N > 10),
            1 - sum(f[1:11])))
cat(sprintf("P(N = 0):  simulada %.4f  Poisson %.4f\n", mean(N == 0),
            f[1]))

# intervalos entre chegadas
cat(sprintf("\nintervalo medio = %.2f min (teoria 10)\n",
            60 * mean(gaps)))
cat(sprintf("P(intervalo > 20 min): simulada %.4f  teoria %.4f\n",
            mean(gaps > 1 / 3), exp(-2)))

# tempo até o 10o paciente: soma de 10 exponenciais ~ Gama(10, 6)
m10 <- 10 * (length(gaps) %/% 10)
T10 <- rowSums(matrix(gaps[1:m10], ncol = 10, byrow = TRUE))
fp9 <- numeric(10); fp9[1] <- exp(-9)
for (k in 1:9) fp9[k + 1] <- fp9[k] * 9 / k
cat(sprintf("\nT10: media = %.3f h (teoria 10/6 = 1,667)\n",
            mean(T10)))
cat(sprintf(paste0("P(T10 <= 1,5 h): simulada %.4f  ",
                   "teoria P(Poi(9) >= 10) = %.4f\n"),
            mean(T10 <= 1.5), 1 - sum(fp9)))

# paradoxo da inspeção: intervalo que contém um instante fixo
inst <- (0:(H - 2)) + 0.5
idx <- findInterval(inst, t) + 1         # primeira chegada após inst
ok <- idx > 1 & idx <= length(t)
comp <- t[idx[ok]] - t[idx[ok] - 1]
cat(sprintf(paste0("\nintervalo que contem a inspecao: ",
                   "media = %.2f min (teoria 20)\n"),
            60 * mean(comp)))
