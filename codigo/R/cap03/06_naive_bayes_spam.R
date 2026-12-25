# Cap. 3: Um filtro de spam naive Bayes.
# Treino: 400 spam e 600 legítimas; nº de mensagens com cada palavra
palavras <- c("grátis", "promoção", "clique", "urgente",
              "reunião", "relatório")
n_s <- 400; n_h <- 600
c_s <- c(240, 160, 200, 120, 8, 4)
c_h <- c(12, 30, 24, 60, 180, 150)
p_s <- (c_s + 1) / (n_s + 2)          # suavização de Laplace
p_h <- (c_h + 1) / (n_h + 2)
cat("palavra     P(w|spam)  P(w|leg)  log RV(pres)  log RV(aus)\n")
for (j in seq_along(palavras)) {
  cat(sprintf("%s%s  %9.3f  %8.3f  %12.2f  %11.2f\n", palavras[j],
              strrep(" ", 10 - nchar(palavras[j])), p_s[j], p_h[j],
              log(p_s[j] / p_h[j]),
              log((1 - p_s[j]) / (1 - p_h[j]))))
}
posterior <- function(x) {
  contrib <- ifelse(x == 1, log(p_s / p_h),
                    log((1 - p_s) / (1 - p_h)))
  lo <- log(n_s / n_h) + sum(contrib)
  c(1 / (1 + exp(-lo)), lo)
}
msgs <- list("'clique grátis, urgente'" = c(1, 0, 1, 1, 0, 0),
             "'relatório da reunião, urgente'" = c(0, 0, 0, 1, 1, 1),
             "'promoção: reunião grátis'" = c(1, 1, 0, 0, 1, 0))
for (nome in names(msgs)) {
  r <- posterior(msgs[[nome]])
  cat(sprintf("\n%s\n", nome))
  cat(sprintf("  log-chance a posteriori = %.2f, P(spam) = %.4f\n",
              r[2], r[1]))
}
