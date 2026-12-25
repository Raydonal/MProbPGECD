# Cap. 1: Contagem em modelos de linguagem (pass@k, n-gramas).
source("R/comum/gerador.R")

passk <- function(n, c, k) 1 - choose(n - c, k) / choose(n, k)
ingenuo <- function(n, c, k) 1 - (1 - c / n)^k

cat("1. pass@k com n = 20 tentativas e c = 3 corretas\n")
n <- 20; c3 <- 3
for (k in c(1, 5, 10)) {
  cat(sprintf("k = %2d: não viesado = %.4f, ingênuo = %.4f\n",
              k, passk(n, c3, k), ingenuo(n, c3, k)))
}

cat("\n2. Médias exatas sob o modelo (n = 20, p = 0,10)\n")
p <- 0.10
b <- dbinom(0:n, n, p)
for (k in c(1, 5, 10)) {
  alvo <- 1 - (1 - p)^k
  m1 <- sum(b * passk(n, 0:n, k))
  m2 <- sum(b * ingenuo(n, 0:n, k))
  cat(sprintf("k = %2d: alvo = %.4f, não viesado = %.4f,",
              k, alvo, m1))
  cat(sprintf(" ingênuo = %.4f\n", m2))
}

cat("\n3. Monte Carlo: 20000 réplicas do experimento\n")
R <- 20000
g <- gerador(2027)
u <- matrix(g$unif(R * n), R, n, byrow = TRUE)
cs <- rowSums(u < p)
for (k in c(1, 5, 10)) {
  cat(sprintf("k = %2d: não viesado = %.4f, ingênuo = %.4f\n",
              k, mean(passk(n, cs, k)), mean(ingenuo(n, cs, k))))
}

cat("\n4. n-gramas: V = 10^4 tipos, M = 10^9 ocorrências\n")
V <- 1e4; M <- 1e9
cat(" n      N = V^n     M/N   P(novo não visto)  distintos\n")
for (ng in 1:3) {
  N <- V^ng
  q <- exp(M * log1p(-1 / N))
  dist <- -N * expm1(M * log1p(-1 / N))
  cat(sprintf(" %d %12.0e %7.0e %15.4g %14.6g\n",
              ng, N, M / N, q, dist))
}
N <- V^3
cat(sprintf("distintos (n = 3): %.10g\n",
            -N * expm1(M * log1p(-1 / N))))
cat(sprintf("cota inferior M - C(M,2)/N (n = 3): %.10g\n",
            M - M * (M - 1) / (2 * N)))
cat(sprintf("fração dos trigramas vistos <= M/N = %.4f\n", M / N))
