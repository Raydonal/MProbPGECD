# Cap. 3: Teste diagnóstico, prevalência e valor preditivo.
source("R/comum/gerador.R")
sens <- 0.80; espec <- 0.99
cat(sprintf("Sensibilidade = %.1f, especificidade = %.2f\n", sens,
            espec))
cat(sprintf("Razão de verossimilhança positiva = %.0f\n",
            sens / (1 - espec)))
cat(sprintf("Razão de verossimilhança negativa = %.4f\n",
            (1 - sens) / espec))
cat("\nprevalência   P(+)     VPP      VPN\n")
for (pi0 in c(0.001, 0.01, 0.05, 0.10, 0.30)) {
  ppos <- sens * pi0 + (1 - espec) * (1 - pi0)
  vpp <- sens * pi0 / ppos
  vpn <- espec * (1 - pi0) / (1 - ppos)
  cat(sprintf("%9.3f  %7.4f  %7.4f  %7.4f\n", pi0, ppos, vpp, vpn))
}
# Dois testes positivos, condicionalmente independentes dado o estado
pi0 <- 0.01
chance <- pi0 / (1 - pi0)
for (k in 1:3) {
  chance <- chance * sens / (1 - espec)
  cat(sprintf("Após %d positivo(s): P(doente) = %.4f\n", k,
              chance / (1 + chance)))
}
# Frequências naturais: 100000 pessoas simuladas, prevalência 1%
g <- gerador(2027)
n <- 100000
u <- matrix(g$unif(2 * n), n, 2, byrow = TRUE)
doente <- u[, 1] < pi0
pos <- ifelse(doente, u[, 2] < sens, u[, 2] < 1 - espec)
cat(sprintf("\nSimulação de %d pessoas (prevalência 1%%)\n", n))
cat(sprintf("doentes = %d, positivos = %d\n", sum(doente), sum(pos)))
cat(sprintf("doentes entre os positivos = %d\n", sum(doente & pos)))
cat(sprintf("VPP simulado = %.4f\n", sum(doente & pos) / sum(pos)))
