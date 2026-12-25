# Cap. 6: Dados sintéticos com cópula gaussiana e o que se perde.
source("R/comum/gerador.R")
g <- gerador(2027)
n <- 4000
th <- 2                            # Clayton com tau = 0,5
u <- g$unif(n)
w <- g$unif(n)
v <- (u^(-th) * (w^(-th / (1 + th)) - 1) + 1)^(-1 / th)
x1 <- -log(1 - u)                  # "dados reais": marginais Exp(1)
x2 <- exp(qnorm(v))                # e lognormal
cat(sprintf("Dados: n = %d, cópula de Clayton (theta = 2)\n",
            n))
# sintetizador: escores normais -> rho -> normal -> quantis empíricos
e1 <- qnorm(rank(x1) / (n + 1))
e2 <- qnorm(rank(x2) / (n + 1))
r <- cor(e1, e2)
cat(sprintf("  rho estimado nos escores normais = %.4f\n", r))
z1 <- g$normal(n)
z2 <- r * z1 + sqrt(1 - r^2) * g$normal(n)
s1 <- sort(x1)[ceiling(n * pnorm(z1))]
s2 <- sort(x2)[ceiling(n * pnorm(z2))]
cat("\n                      original   sintético\n")
cat(sprintf("  tau de Kendall        %.4f     %.4f\n",
            cor(x1, x2, method = "kendall"),
            cor(s1, s2, method = "kendall")))
cat(sprintf("  mediana de X1         %.4f     %.4f\n",
            median(x1), median(s1)))
q1 <- quantile(x1, 0.05, type = 1)
q2 <- quantile(x2, 0.05, type = 1)
cat(sprintf("  P(ambas < quantil 5%%) %.4f     %.4f\n",
            mean(x1 < q1 & x2 < q2), mean(s1 < q1 & s2 < q2)))
cg <- function(u, rho) {
  a <- qnorm(u)
  f <- function(x) dnorm(x) * pnorm((a - rho * x) / sqrt(1 - rho^2))
  integrate(f, -Inf, a, abs.tol = 1e-13)$value
}
cat(sprintf("  C(0,05; 0,05) exata: Clayton %.4f, gaussiana %.4f\n",
            (2 * 0.05^(-th) - 1)^(-1 / th), cg(0.05, sin(pi / 4))))
