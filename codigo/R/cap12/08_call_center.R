# Cap. 12: Chamadas numa central: Poisson, afinamento e picos.
source("R/comum/gerador.R")
lam <- function(t) 20 + 40 * sin(pi * (t - 8) / 5)^2  # chamadas/hora
lmax <- 60                                   # cota superior de lam
Lam <- integrate(lam, 8, 18)$value
Lpico <- integrate(lam, 10, 11)$value
cat(sprintf("Esperado no dia (8h-18h): %.2f chamadas\n", Lam))
cat(sprintf("Esperado entre 10h e 11h: %.2f chamadas\n", Lpico))
cat(sprintf("P(N[10,11) >= 70) Poisson exata: %.4f\n",
            1 - ppois(69, Lpico)))
# Simulação de 200 dias por afinamento (Lewis-Shedler)
g <- gerador(2027)
D <- 200; pu <- 0.1  # 10% das chamadas urgentes
tot <- pico <- urg <- comuns <- numeric(D)
for (d in 1:D) {
  t <- 8
  repeat {
    t <- t - log(g$unif(1)) / lmax           # candidato: Poisson(60)
    if (t >= 18) break
    if (g$unif(1) < lam(t) / lmax) {  # aceita com prob lam/lmax
      tot[d] <- tot[d] + 1
      if (t >= 10 && t < 11) pico[d] <- pico[d] + 1
      if (g$unif(1) < pu) urg[d] <- urg[d] + 1
      else comuns[d] <- comuns[d] + 1
    }
  }
}
cat(sprintf("\n%d dias simulados\n", D))
cat(sprintf("Total diário : média %.2f, variância %.2f\n",
            mean(tot), var(tot)))
cat(sprintf("Pico 10h-11h : média %.2f, P(>= 70) = %.4f\n",
            mean(pico), mean(pico >= 70)))
cat(sprintf("Urgentes     : média %.2f, variância %.2f\n",
            mean(urg), var(urg)))
cat(sprintf("Corr(urgentes, comuns) = %.3f\n", cor(urg, comuns)))
