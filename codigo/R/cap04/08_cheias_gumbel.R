# Cap. 4: Chuvas extremas: máximos anuais e o nível de retorno.
source("R/comum/gerador.R")
# Chuva diária ~ Exp(média 8 mm); 365 dias por ano;
# 60 anos de registro
media <- 8; dias <- 365; anos <- 60; T <- 100
g <- gerador(2027)
chuva <- matrix(-media * log(g$unif(dias * anos)), anos, dias,
                byrow = TRUE)
M <- apply(chuva, 1, max)                 # máximos anuais
x_exato <- -media * log(1 - (1 - 1 / T)^(1 / dias))
x_gumbel <- media * (log(dias) - log(-log(1 - 1 / T)))
cat(sprintf("Nível de 100 anos exato  (F^365)  = %.2f mm\n", x_exato))
cat(sprintf("Nível de 100 anos Gumbel (aprox.) = %.2f mm\n",
            x_gumbel))
cat(sprintf("Máximos anuais: média %.2f, d.p. %.2f, maior %.2f\n",
            mean(M), sd(M), max(M)))
beta <- sd(M) * sqrt(6) / pi              # momentos da Gumbel
mu <- mean(M) - 0.5772156649 * beta
x_est <- mu - beta * log(-log(1 - 1 / T))
cat(sprintf("Gumbel ajustada: mu = %.2f, beta = %.2f\n", mu, beta))
cat(sprintf("Nível de 100 anos estimado        = %.2f mm\n", x_est))
cat(sprintf("Anos acima do nível exato: %d de %d\n",
            sum(M > x_exato), anos))
cat(sprintf("P(ao menos uma cheia de 100 anos em 30 anos) = %.4f\n",
            1 - (1 - 1 / T)^30))
