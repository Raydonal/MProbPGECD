# Cap. 5: Poisson em dados clássicos: Bortkiewicz e Rutherford.
ajuste <- function(nome, contagens, ult) {
  # ajusta Poisson; a classe 'ult' agrupa 'ult ou mais'
  k <- seq_along(contagens) - 1
  cc <- contagens
  n <- sum(cc)
  media <- sum(k * cc) / n
  v <- sum((k - media)^2 * cc) / (n - 1)
  f <- numeric(ult + 1); f[1] <- exp(-media)
  for (j in 1:ult) f[j + 1] <- f[j] * media / j
  f[ult + 1] <- 1 - sum(f[1:ult])
  obs <- c(cc[1:ult], sum(cc[(ult + 1):length(cc)]))
  esp <- n * f
  cat(sprintf("%s: n = %d, media = %.3f, var = %.3f\n", nome, n,
              media, v))
  cat("  k  observado  esperado\n")
  for (j in 0:ult) {
    rot <- if (j == ult) sprintf("%2d+", j) else sprintf("%3d", j)
    cat(sprintf("%s %10d %9.1f\n", rot, obs[j + 1], esp[j + 1]))
  }
  qui <- sum((obs - esp)^2 / esp)
  cat(sprintf("qui-quadrado de Pearson = %.2f (%d g.l.)\n\n", qui,
              ult - 1))
}

# Bortkiewicz (1898): mortes por coice de cavalo, 10 corpos x 20 anos
ajuste("Bortkiewicz", c(109L, 65L, 22L, 3L, 1L), 3)
# Rutherford e Geiger (1910): partículas alfa,
# 2608 intervalos de 7,5 s
ajuste("Rutherford-Geiger",
       c(57L, 203L, 383L, 525L, 532L, 408L, 273L, 139L, 45L, 27L, 10L,
         4L, 0L, 1L, 1L), 10)
