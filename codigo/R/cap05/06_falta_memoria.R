# Cap. 5: Falta de memória: exponencial, Weibull e Pareto.
source("R/comum/gerador.R")
g <- gerador(2027)
n <- 100000
cc <- 1 / gamma(1.5)                     # escala da Weibull (média 1)
amostras <- list(
  "Exp(1)" = -log(g$unif(n)),
  "Weibull(k=2)" = cc * sqrt(-log(g$unif(n))),
  "Lomax(3; 2)" = 2 * (g$unif(n)^(-1 / 3) - 1)
)
teoria <- list(
  "Exp(1)" = function(s) c(exp(-1), 1),
  "Weibull(k=2)" = function(s) c(exp(-((s + 1)^2 - s^2) / cc^2), NA),
  "Lomax(3; 2)" = function(s) c(((2 + s) / (3 + s))^3, (2 + s) / 2)
)
cat("Todas com media 1. Idade s = tempo ja vivido.\n")
for (nome in names(amostras)) {
  t <- amostras[[nome]]
  cat(sprintf("\n%s: media amostral = %.3f\n", nome, mean(t)))
  cat("   s  P(T>s+1|T>s)  teoria   vida residual media\n")
  for (s in c(0, 0.5, 1, 2)) {
    viv <- t[t > s]
    th <- teoria[[nome]](s)
    rt <- if (is.na(th[2])) "" else sprintf(" (teoria %.2f)", th[2])
    cat(sprintf("%4.1f %12.4f %8.4f %9.3f%s\n", s, mean(viv > s + 1),
                th[1], mean(viv - s), rt))
  }
}
