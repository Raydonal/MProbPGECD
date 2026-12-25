# Cap. 6: Gradiente de uma esperança: reparametrização e escore.
source("R/comum/gerador.R")
# L(mu, sigma) = E f(Z), Z ~ N(mu, sigma^2), f(z) = z^2
# dL/dmu = 2 mu. Estimadores de uma amostra:
#   reparametrização: f'(mu + sigma e) = 2 (mu + sigma e)
#   escore: f(Z) (Z - mu) / sigma^2
mu <- 1; sigma <- 1; N <- 100000
g <- gerador(2027)
e <- g$normal(N)
z <- mu + sigma * e
rep <- 2 * z
esc <- z^2 * (z - mu) / sigma^2
cat(sprintf("mu = %g, sigma = %g, dL/dmu = %g; %d sorteios\n",
            mu, sigma, 2 * mu, N))
cat("                 média   variância  (teoria: média, var)\n")
cat(sprintf("reparametrização %6.3f %9.3f   (2, 4)\n",
            mean(rep), var(rep)))
cat(sprintf("escore           %6.3f %9.3f   (2, 30)\n",
            mean(esc), var(esc)))
cat("Sorteios para erro-padrão 0,01 (variância teórica / 0,0001):\n")
cat(sprintf("  reparametrização: %d; escore: %d\n", 4 / 1e-4,
            30 / 1e-4))
