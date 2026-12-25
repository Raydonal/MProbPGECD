# Cap. 6: Leilões de primeiro e segundo preço.
source("R/comum/gerador.R")
n <- 5; R <- 100000
g <- gerador(2027)
v <- t(apply(matrix(g$unif(n * R), ncol = n, byrow = TRUE), 1, sort))
seg <- v[, n - 1]                 # 2o maior valor: preço pago
pri <- (n - 1) / n * v[, n]       # lance de equilíbrio do vencedor
vr <- function(z) mean((z - mean(z))^2)
cat(sprintf("%d licitantes com valores U(0,1) independentes\n", n))
cat("                    receita média   variância\n")
cat(sprintf("  segundo preço:      %.4f        %.4f\n", mean(seg),
            vr(seg)))
cat(sprintf("  primeiro preço:     %.4f        %.4f\n", mean(pri),
            vr(pri)))
cat(sprintf("  teoria (média):     %.4f\n", (n - 1) / (n + 1)))
vs <- 2 * (n - 1) / ((n + 1)^2 * (n + 2))
vp <- ((n - 1) / n)^2 * n / ((n + 1)^2 * (n + 2))
cat(sprintf("  teoria (var.):      2o preço %.4f, 1o preço %.4f\n",
            vs, vp))
cat(sprintf("  P(receita 2o preço < 0,5) = %.4f\n", mean(seg < 0.5)))
cat(sprintf("  P(receita 1o preço < 0,5) = %.4f\n", mean(pri < 0.5)))
