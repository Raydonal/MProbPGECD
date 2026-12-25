# Cap. 6: Normal multivariada, branqueamento e condicional.
source("R/comum/gerador.R")
g <- gerador(2027)
n <- 100000
mu <- c(1, -1)
S <- matrix(c(4, 1.2, 1.2, 1), 2)
L <- t(chol(S))                    # S = L L^T, L triangular inferior
cat("(1) X = mu + L Z, com S = L L^T (Cholesky)\n")
cat(sprintf("  L = [%.1f %.1f; %.1f %.1f]\n",
            L[1, 1], L[1, 2], L[2, 1], L[2, 2]))
z <- matriz_normal(g, n, 2)
x <- sweep(z %*% t(L), 2, mu, "+")
cat(sprintf("  média amostral     = (%.4f, %.4f)\n",
            mean(x[, 1]), mean(x[, 2])))
v <- cov(x)
cat(sprintf("  cov. amostral      = [%.4f %.4f; %.4f %.4f]\n",
            v[1, 1], v[1, 2], v[2, 1], v[2, 2]))

cat("\n(2) Branqueamento W = L^{-1}(X - mu)\n")
w <- t(solve(L, t(sweep(x, 2, mu))))
vw <- cov(w)
cat(sprintf("  cov. amostral de W = [%.4f %.4f; %.4f %.4f]\n",
            vw[1, 1], vw[1, 2], vw[2, 1], vw[2, 2]))
d2 <- rowSums(w^2)                 # distância de Mahalanobis^2
q95 <- qchisq(0.95, 2)
cat(sprintf("  P(D2 > %.4f) simulada = %.4f  (exata 0,05)\n",
            q95, mean(d2 > q95)))

cat("\n(3) Condicional de X1 dado X2 = 0 (janela |X2| < 0,05)\n")
jan <- abs(x[, 2]) < 0.05
m_t <- mu[1] + S[1, 2] / S[2, 2] * (0 - mu[2])
v_t <- S[1, 1] - S[1, 2]^2 / S[2, 2]
cat(sprintf("  pontos na janela   = %d\n", sum(jan)))
cat(sprintf("  média: simulada %.4f, teoria %.4f\n",
            mean(x[jan, 1]), m_t))
cat(sprintf("  var.:  simulada %.4f, teoria %.4f\n",
            var(x[jan, 1]), v_t))

cat("\n(4) Processo gaussiano, k(s,t) = exp(-(s-t)^2/2)\n")
k <- function(a, b) exp(-outer(a, b, "-")^2 / 2)
s_obs <- c(0, 1)
y_obs <- c(1, 0.5)
K <- k(s_obs, s_obs)
for (s0 in c(0.5, 3)) {
  ks <- k(s0, s_obs)
  m <- ks %*% solve(K, y_obs)
  vv <- 1 - ks %*% solve(K, t(ks))
  cat(sprintf("  s* = %.1f: média %.4f, variância %.4f\n",
              s0, m, vv))
}
