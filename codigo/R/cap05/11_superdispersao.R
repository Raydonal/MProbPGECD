# Cap. 5: Superdispersão: acidentes de operárias.
# Greenwood e Yule (1920): acidentes por operária em 5 semanas,
# 647 mulheres numa fábrica de munição (classes 0, 1, ..., 5)
obs <- c(447, 132, 42, 21, 3, 2)
k <- 0:5
n <- sum(obs)
m <- sum(k * obs) / n
v <- sum((k - m)^2 * obs) / (n - 1)
cat(sprintf("n = %d, media = %.4f, var = %.4f, var/media = %.2f\n",
            n, m,
            v, v / m))

# Poisson com a mesma média
fp <- numeric(6); fp[1] <- exp(-m)
for (j in 1:5) fp[j + 1] <- fp[j] * m / j
# Binomial negativa (r, p) pelo método dos momentos:
# média r(1-p)/p, variância r(1-p)/p^2  =>  p = m/v, r = m p/(1-p)
p <- m / v
r <- m * p / (1 - p)
fn <- numeric(6); fn[1] <- p^r
for (j in 1:5) fn[j + 1] <- fn[j] * (j - 1 + r) / j * (1 - p)
cat(sprintf("binomial negativa: r = %.3f, p = %.3f\n", r, p))
cat(sprintf("(mistura Poisson-gama: lambda ~ Gama(%.3f, %.3f))\n", r,
            p / (1 - p)))
cat("  k  observado  Poisson   BN\n")
for (j in 0:5) {
  ult <- j == 5
  ep <- if (ult) n * (1 - sum(fp[1:5])) else n * fp[j + 1]
  en <- if (ult) n * (1 - sum(fn[1:5])) else n * fn[j + 1]
  rot <- if (ult) " 5+" else sprintf("%3d", j)
  cat(sprintf("%s %10d %8.1f %7.1f\n", rot, obs[j + 1], ep, en))
}
for (v2 in list(list("Poisson", fp), list("BN", fn))) {
  f <- v2[[2]]
  e <- n * c(f[1:5], 1 - sum(f[1:5]))
  e3 <- c(e[1:3], sum(e[4:6])); o3 <- c(obs[1:3], sum(obs[4:6]))
  cat(sprintf("qui-quadrado %s (classes 0,1,2,3+) = %.1f\n", v2[[1]],
              sum((o3 - e3)^2 / e3)))
}
