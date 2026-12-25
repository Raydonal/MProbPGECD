# Cap. 13: Epidemias como percolação: limiar e vacinação.
source("R/comum/gerador.R")
# G(n, p) por saltos geométricos (Batagelj-Brandes); vértices 0..n-1
gnp <- function(n, p, g) {
  cap <- ceiling(p * n * (n - 1) / 2 + 10 * sqrt(p * n * n) + 100)
  A <- integer(cap); B <- integer(cap); m <- 0
  lp <- log(1 - p); v <- 1; w <- -1
  while (v < n) {
    w <- w + 1 + floor(log(g$unif(1)) / lp)
    while (w >= v && v < n) { w <- w - v; v <- v + 1 }
    if (v < n) {
      m <- m + 1
      if (m > cap) { cap <- 2 * cap; length(A) <- cap
        length(B) <- cap }
      A[m] <- v; B[m] <- w
    }
  }
  cbind(A[seq_len(m)], B[seq_len(m)])
}
# tamanhos das componentes (união-busca)
componentes <- function(n, ar) {
  pai <- 1:n
  raiz <- function(x) {
    while (pai[x] != x) { pai[x] <<- pai[pai[x]]; x <- pai[x] }
    x
  }
  for (i in seq_len(nrow(ar))) {
    ra <- raiz(ar[i, 1] + 1); rb <- raiz(ar[i, 2] + 1)
    if (ra != rb) pai[ra] <- rb
  }
  r <- vapply(1:n, raiz, 1)
  sort(as.vector(table(r)), decreasing = TRUE)
}
# maior solução de r = 1 - exp(-c r) (sobrevivência do GW)
rho <- function(c) {
  if (c <= 1) return(0)
  r <- 1; for (i in 1:2000) r <- 1 - exp(-c * r)
  r
}
# cauda P(D >= k) ~ k^(-1,5), truncada em kmax
graus_pareto <- function(n, kmax, g)
  pmin(floor(1.5 * g$unif(n)^(-2 / 3)), kmax)
# pareamento uniforme das semiarestas (Fisher-Yates); vértices 1..n
pareamento <- function(d, g) {
  s <- rep(seq_along(d), d)
  for (i in (length(s) - 1):1) {
    j <- floor(g$unif(1) * (i + 1))
    tmp <- s[i + 1]; s[i + 1] <- s[j + 1]; s[j + 1] <- tmp
  }
  matrix(s, ncol = 2, byrow = TRUE)
}
# mantém cada aresta com probabilidade T; fração do maior
percolar <- function(n, ar, T, g) {
  u <- g$unif(nrow(ar))
  componentes(n, ar[u < T, , drop = FALSE])[1] / n
}
n <- 5000; R <- 5
g <- gerador(2027)
c <- 4
er <- gnp(n, c / n, g)
d <- graus_pareto(n, 100, g)
if (sum(d) %% 2 == 1) d[1] <- d[1] + 1
cm <- pareamento(d, g) - 1
cm <- cm[cm[, 1] != cm[, 2], ]
nu <- sum(d * (d - 1)) / sum(d)
cat(sprintf("n = %d; ER com c = %g: limiar T = 1/c = %.3f\n", n, c,
            1 / c))
cat(sprintf("Configuração (Pareto): grau médio %.3f, nu = %.3f,\n",
            sum(d) / n, nu))
cat(sprintf("  limiar T = 1/nu = %.3f\n", 1 / nu))
cat(sprintf("%5s %8s %8s %8s\n", "T", "ER sim.", "rho(cT)",
            "config."))
for (T in c(0.05, 0.1, 0.2, 0.25, 0.3, 0.4, 0.5)) {
  s1 <- mean(replicate(R, percolar(n, er, T, g)))
  s2 <- mean(replicate(R, percolar(n, cm, T, g)))
  cat(sprintf("%5.2f %8.4f %8.4f %8.4f\n", T, s1, rho(c * T), s2))
}
# vacinação de 20% na rede de configuração, T = 0,5
de <- as.vector(t(cm)); para <- as.vector(t(cm[, 2:1]))
viz <- split(para, factor(de, levels = 0:(n - 1)))
alvo <- n %/% 5
aleat <- integer(0)
while (length(aleat) < alvo)
  aleat <- union(aleat, floor(g$unif(1) * n))
conh <- integer(0)
while (length(conh) < alvo) {
  v <- floor(g$unif(1) * n); w <- viz[[v + 1]]
  if (length(w)) conh <- union(conh, w[floor(g$unif(1) *
                                             length(w)) + 1])
}
cat(sprintf(paste("Vacinação de %d pessoas (20%%), T = 0,5,",
                  "rede config.:\n"), alvo))
vacs <- list("nenhuma" = integer(0), "aleatória" = aleat,
             "de conhecidos" = conh)
for (nome in names(vacs)) {
  vac <- vacs[[nome]]
  rest <- cm[!(cm[, 1] %in% vac) & !(cm[, 2] %in% vac), ]
  s <- mean(replicate(R, percolar(n, rest, 0.5, g)))
  gv <- if (length(vac)) mean(d[vac + 1]) else 0
  cat(sprintf("  %s: grau médio dos vacinados %6.2f, surto %.4f\n",
              format(nome, width = 13, justify = "right"), gv, s))
}
