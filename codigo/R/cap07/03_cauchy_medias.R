# Cap. 7: Médias que não se estabilizam: Cauchy x normal.
source("R/comum/gerador.R")
g <- gerador(2027)
n <- 100000
cauchy <- tan(pi * (g$unif(n) - 0.5))
normal <- g$normal(n)
mc <- cumsum(cauchy) / (1:n)
mn <- cumsum(normal) / (1:n)
cat("      n   média Cauchy   média normal\n")
for (k in c(10, 100, 1000, 10000, 100000)) {
  cat(sprintf("%7d %14.4f %14.4f\n", k, mc[k], mn[k]))
}
i <- which.max(abs(cauchy))
cat(sprintf("Maior |valor| Cauchy: %.1f (posição %d)\n",
            cauchy[i], i))
cat(sprintf("Maior |valor| normal: %.2f\n", max(abs(normal))))
