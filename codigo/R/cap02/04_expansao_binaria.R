# Cap. 2: A moeda infinita e a expansão binária de U(0,1).
source("R/comum/gerador.R")

g <- gerador(2027)
M <- 10000
# (a) de U(0,1) para a moeda: dígitos binários de u
u <- g$unif(M)
b <- sapply(1:20, function(k) floor(u * 2^k) %% 2)
cat("(a) dígitos binários de U ~ U(0,1)\n")
cat(sprintf("freq(b1 = 1)       = %.4f  (1/2)\n", mean(b[, 1])))
cat(sprintf("freq(b2 = 1)       = %.4f  (1/2)\n", mean(b[, 2])))
cat(sprintf("freq(b20 = 1)      = %.4f  (1/2)\n", mean(b[, 20])))
f10 <- mean(b[, 1] == 1 & b[, 2] == 0)
cat(sprintf("freq(b1=1, b2=0)   = %.4f  (1/4)\n", f10))
f101 <- mean(b[, 1] == 1 & b[, 2] == 0 & b[, 3] == 1)
cat(sprintf("freq(b1b2b3 = 101) = %.4f  (1/8)\n", f101))
# (b) da moeda para U(0,1): 30 lançamentos honestos
cc <- matrix(g$unif(M * 30) < 0.5, M, 30, byrow = TRUE)
U <- as.vector(cc %*% 0.5^(1:30))
cat("(b) U = soma b_k 2^-k com 30 lançamentos\n")
for (t in c(0.1, 0.3, 0.5, 0.9))
  cat(sprintf("freq(U <= %.1f) = %.4f\n", t, mean(U <= t)))
