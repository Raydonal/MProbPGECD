# Cap. 11: Gráfico de controle da média: alarmes falsos e poder.
a0 <- 2 * pnorm(3, lower.tail = FALSE)
cat(sprintf("Limites mu +/- 3 sigma/raiz(n): alarme falso = %.5f\n",
            a0))
cat(sprintf("CMS0 = %.1f\n", 1 / a0))
cat("\nDeslocamento delta (em sigma) -> P(sinal) e CMS1\n")
cat("delta    n=1: P    CMS1     n=5: P    CMS1\n")
for (d in c(0.5, 1, 1.5, 2)) {
  lin <- sprintf("%5.1f", d)
  for (n in c(1, 5)) {
    r <- sqrt(n) * d
    ps <- pnorm(3 - r, lower.tail = FALSE) + pnorm(-3 - r)
    lin <- paste0(lin, sprintf("   %8.4f  %6.1f", ps, 1 / ps))
  }
  cat(lin, "\n", sep = "")
}
cat("\nProcesso Exp(1), subgrupos de tamanho n, limites normais:\n")
for (n in c(5, 20, 100)) {
  ls <- 1 + 3 / sqrt(n); li <- 1 - 3 / sqrt(n)
  acima <- pgamma(ls, n, rate = n, lower.tail = FALSE)
  abaixo <- if (li > 0) pgamma(li, n, rate = n) else 0
  cat(sprintf(
    "  n = %3d: P(acima) = %.5f, P(abaixo) = %.5f, CMS0 = %.0f\n",
              n, acima, abaixo, 1 / (acima + abaixo)))
}
