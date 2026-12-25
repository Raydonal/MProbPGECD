# Cap. 6: Correlação zero não é independência.
source("R/comum/gerador.R")
g <- gerador(2027)
n <- 100000
x <- g$normal(n)
y <- x^2
cat("(1) X ~ N(0,1) e Y = X^2\n")
cat(sprintf("  correlação amostral(X, Y)   = %.4f\n", cor(x, y)))
a <- abs(x) <= 0.5
b <- y > 1
cat(sprintf("  P(|X| <= 0,5 e Y > 1)       = %.4f\n", mean(a & b)))
cat(sprintf("  P(|X| <= 0,5) * P(Y > 1)    = %.4f\n",
            mean(a) * mean(b)))

# (2) marginais normais, conjunta não normal: W = S X
s <- ifelse(g$unif(n) < 0.5, -1, 1)
w <- s * x
cat("\n(2) W = S X, S = +-1 com prob. 1/2, independente de X\n")
cat(sprintf("  P(W <= 1) simulada          = %.4f\n", mean(w <= 1)))
cat(sprintf("  Phi(1)                      = %.4f\n", pnorm(1)))
cat(sprintf("  correlação amostral(X, W)   = %.4f\n", cor(x, w)))
cat(sprintf("  P(X + W = 0) simulada       = %.4f\n",
            mean(x + w == 0)))
cat(sprintf("  P(|W| = |X|)                = %.4f\n",
            mean(abs(w) == abs(x))))
