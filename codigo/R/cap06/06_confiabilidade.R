# Cap. 6: Confiabilidade de sistemas em série, paralelo e 2-de-3.
source("R/comum/gerador.R")
lam <- 1 / 1000         # taxa de falha por hora (média 1000 h)
t <- 500                # horizonte de missão (h)
g <- gerador(2027)
R <- 100000
x <- matrix(-log(g$unif(3 * R)) / lam, ncol = 3, byrow = TRUE)
x <- t(apply(x, 1, sort))
vidas <- list(x[, 1], x[, 2], x[, 3])
p <- exp(-lam * t)
exato_R <- c(p^3, 3 * p^2 - 2 * p^3, 1 - (1 - p)^3)
exato_m <- c(1 / (3 * lam), (1 / 3 + 1 / 2) / lam,
             (1 / 3 + 1 / 2 + 1) / lam)
nomes <- c("série", "2-de-3", "paralelo")
cat("3 componentes Exp(média 1000 h); missão de 500 h\n")
cat("  sistema      vida média (sim/exata)   R(500) (sim/exata)\n")
for (i in 1:3)
  cat(sprintf("  %s   %7.1f / %7.1f          %.4f / %.4f\n",
              formatC(nomes[i], width = -9), mean(vidas[[i]]),
              exato_m[i], mean(vidas[[i]] > t), exato_R[i]))
