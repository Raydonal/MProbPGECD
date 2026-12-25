# Cap. 3: Paradoxo de Simpson no tratamento de cálculo renal.
# Charig et al. (1986): sucessos / pacientes
dados <- list(
  "A (cirurgia aberta)" = list(pequeno = c(81, 87),
                               grande = c(192, 263)),
  "B (percutânea)" = list(pequeno = c(234, 270), grande = c(55, 80)))
for (trat in names(dados)) {
  cat(trat, "\n", sep = "")
  gr <- dados[[trat]]
  s_tot <- 0; n_tot <- 0
  for (tam in names(gr)) {
    s <- gr[[tam]][1]; n <- gr[[tam]][2]
    cat(sprintf("  cálculo %-8s: %3d/%3d = %.3f\n", tam, s, n, s / n))
    s_tot <- s_tot + s; n_tot <- n_tot + n
  }
  cat(sprintf("  total           : %3d/%3d = %.3f\n", s_tot, n_tot,
              s_tot / n_tot))
  cat(sprintf("  fração de cálculos pequenos = %.3f\n",
              gr$pequeno[2] / n_tot))
}
# Padronização: pesos comuns (todos os 700 pacientes)
n_peq <- 87 + 270; n_gde <- 263 + 80
w <- n_peq / (n_peq + n_gde)
cat(sprintf("\nPeso comum dos pequenos = %.3f\n", w))
for (trat in names(dados)) {
  gr <- dados[[trat]]
  tp <- gr$pequeno[1] / gr$pequeno[2]
  tg <- gr$grande[1] / gr$grande[2]
  cat(sprintf("%s: taxa padronizada = %.3f\n", trat,
              w * tp + (1 - w) * tg))
}
