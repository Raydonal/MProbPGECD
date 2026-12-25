# Cap. 3: A urna de Pólya e o limite Beta.
source("R/comum/gerador.R")
r0 <- 2; b0 <- 1                    # bolas iniciais: verm., brancas
M <- 2000; n <- 500                 # urnas e retiradas por urna
g <- gerador(2027)
U <- matrix(g$unif(M * n), M, n, byrow = TRUE)   # linha i = urna i
r <- rep(r0, M); b <- rep(b0, M)
for (t in 1:n) {
  sai_v <- U[, t] < r / (r + b)
  if (t == 10) verm10 <- sai_v
  r <- r + sai_v; b <- b + !sai_v
}
frac <- r / (r + b)
a <- r0; bb <- b0
m_beta <- a / (a + bb)
v_beta <- a * bb / ((a + bb)^2 * (a + bb + 1))
cat(sprintf("%d urnas, %d retiradas, início (%d V, %d B)\n", M, n,
            r0, b0))
cat(sprintf(paste("P(10a retirada vermelha): simulada = %.4f,",
                  "exata = %.4f\n"),
            mean(verm10), r0 / (r0 + b0)))
cat(sprintf("Fração final: média = %.4f (Beta: %.4f)\n", mean(frac),
            m_beta))
cat(sprintf("Fração final: var   = %.4f (Beta: %.4f)\n",
            mean((frac - mean(frac))^2), v_beta))
cat(sprintf("P(fração final < 1/2) = %.4f (Beta(2,1): %.4f)\n",
            mean(frac < 0.5), 0.25))
