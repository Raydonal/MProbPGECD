# Cap. 2: Informação como sigma-álgebra: o que o investidor sabe.

# Três pregões; cada um sobe (S) ou desce (D). F_t é gerada pelos t
# primeiros movimentos: seus átomos fixam o prefixo de tamanho t.
pad <- function(s, w) paste0(s, strrep(" ", w - nchar(s)))
T <- 3
grade <- expand.grid(rep(list(c("S", "D")), T))[, T:1]
omega <- apply(grade, 1, paste0, collapse = "")

atomos <- function(t) {
  pref <- substr(omega, 1, t)
  unname(split(omega, factor(pref, levels = unique(pref))))
}
mensuravel <- function(evento, t) {
  # evento pertence a F_t sse é união de átomos de F_t
  all(sapply(atomos(t), function(a)
    all(a %in% evento) || !any(a %in% evento)))
}
nS <- function(w) nchar(gsub("D", "", w))
eventos <- list(
  "S1: subiu no 1o pregão" = omega[substr(omega, 1, 1) == "S"],
  "P2: preço em t=2 > inicial" = omega[nS(substr(omega, 1, 2)) == 2],
  "A: preço em t=3 > inicial" = omega[nS(omega) >= 2],
  "U: último movimento é S" = omega[substr(omega, 3, 3) == "S"])
cat("t  átomos  #eventos em F_t\n")
for (t in 0:T) {
  na <- length(atomos(t))
  cat(sprintf("%d  %6d  %15d\n", t, na, 2^na))
}
cat("\nevento                        F_0 F_1 F_2 F_3\n")
for (nome in names(eventos)) {
  m <- sapply(0:T, function(t)
    if (mensuravel(eventos[[nome]], t)) "sim" else "não")
  cat(pad(nome, 28), " ", paste(sprintf("%3s", m), collapse = " "),
      "\n", sep = "")
}
cat("\nátomos de F_2: ", paste(sapply(atomos(2), function(a)
  paste0("{", paste(a, collapse = ","), "}")), collapse = "  "),
  "\n", sep = "")
