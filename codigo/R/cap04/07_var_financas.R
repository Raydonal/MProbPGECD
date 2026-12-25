# Cap. 4: Valor em risco como quantil: normal versus caudas pesadas.
source("R/comum/gerador.R")
# vol. diária 1%, carteira de R$ 1 mi
n <- 50000; nu <- 4; sig <- 0.01; V <- 1e6
g <- gerador(2027)
z <- g$normal(n)
u <- matrix(g$unif(2 * n), n, 2, byrow = TRUE)
qui <- -2 * log(u[, 1]) - 2 * log(u[, 2])    # qui-quadrado(4)
tt <- z / sqrt(qui / nu)                     # t de Student(4)
rn <- sig * z                                # retorno normal
rt <- sig * tt * sqrt((nu - 2) / nu)         # t com var. sig^2
k <- as.integer(0.01 * n)                    # 1% piores dias
var_es <- function(r) {
  perdas <- sort(-r, decreasing = TRUE)
  c(perdas[k], mean(perdas[1:k]))
}
dp <- function(z) sqrt(mean((z - mean(z))^2))
cat(sprintf("Desvio-padrão amostral: normal %.5f, t %.5f\n", dp(rn),
            dp(rt)))
qn <- qnorm(0.99); qt4 <- qt(0.99, nu) * sqrt((nu - 2) / nu)
cat(sprintf(paste("Quantis teóricos 99%% (em desvios-padrão):",
                  "normal %.3f, t %.3f\n"), qn, qt4))
for (nome in c("normal", "t(4)  ")) {
  r <- if (nome == "normal") rn else rt
  ve <- var_es(r)
  cat(sprintf("%s: VaR99 = R$ %8.0f   ES99 = R$ %8.0f\n",
              nome, V * ve[1], V * ve[2]))
}
cat(sprintf("Pior dia: normal R$ %.0f, t R$ %.0f\n",
            V * (-min(rn)), V * (-min(rt))))
