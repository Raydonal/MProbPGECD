# Cap. 14: Viés de colisor: talento, contatos e contratação.
source("R/comum/gerador.R")
g <- gerador(2027); n <- 20000
x <- g$normal(n)                      # talento
z <- g$normal(n)                      # rede de contatos
e <- g$normal(n)                      # ruído da avaliação
s <- x + z + e                        # nota do processo seletivo
sel <- s > quantile(s, 0.9, type = 1) # contrata os 10% melhores
cat(sprintf("Cor(talento, contatos) na população : %7.4f\n",
            cor(x, z)))
cat(sprintf("Cor(talento, contatos) contratados  : %7.4f\n",
            cor(x[sel], z[sel])))
# Condicionar no colisor S = X + Z + e (Var e = 1): teoria -1/2
rx <- resid(lm(x ~ s)); rz <- resid(lm(z ~ s))
cat(sprintf("Cor parcial dado S (simulada)       : %7.4f\n",
            cor(rx, rz)))
cat(sprintf("Cor parcial dado S (teórica)        : %7.4f\n", -0.5))
# Ajustar pelo colisor num modelo de regressão
b <- coef(lm(z ~ x + s))["x"]
cat(sprintf("Coef. de X em Z ~ X + S (verdade 0) : %7.4f\n", b))
