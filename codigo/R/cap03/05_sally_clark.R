# Cap. 3: O caso Sally Clark e a falácia do promotor.
mil <- function(x) formatC(x, format = "d", big.mark = ".",
                              decimal.mark = ",")
p1 <- 1 / 8543
cat("Argumento de Meadow (independência)\n")
cat(sprintf("P(duas SMSI) = (1/8543)^2 = 1/%s\n",
            mil(round(1 / p1^2))))
# Dependência: P(2a SMSI | 1a) muito maior que p1
for (p2 in c(1 / 300, 1 / 100)) {
  p <- p1 * p2
  cat(sprintf("P(2a|1a) = 1/%.0f: P(duas SMSI) = 1/%s\n", 1 / p2,
              mil(round(1 / p))))
}
# Comparar hipóteses: razão de chances a posteriori (Hill, 2004)
cat("\nChance (duas SMSI : dois homicídios) e P(inocente)\n")
for (r in c(4.5, 9.0)) {
  cat(sprintf("  %.1f:1  ->  P(inocente | duas mortes) = %.3f\n", r,
              r / (1 + r)))
}
# Falácia do promotor em DNA
pm <- 1e-6; pop <- 5e6
esperados <- pm * (pop - 1)
cat("\nDNA: P(coincidência ao acaso) = 1 em 1 milhão\n")
cat(sprintf("Inocentes compatíveis esperados em 5 milhões: %.1f\n",
            esperados))
cat(sprintf("P(culpado | compatível) = %.3f\n", 1 / (1 + esperados)))
