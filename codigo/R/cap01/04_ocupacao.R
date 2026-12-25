# Cap. 1: Bolas e urnas: estatísticas MB, BE e FD.
n <- 2; k <- 3                 # 2 partículas, 3 estados
mb <- expand.grid(a = 1:k, b = 1:k)
be <- mb[mb$a <= mb$b, ]
fd <- mb[mb$a < mb$b, ]
cat("Configurações de 2 partículas em 3 estados\n")
for (nm in c("MB", "BE", "FD")) {
  conf <- list(MB = mb, BE = be, FD = fd)[[nm]]
  mesma <- sum(conf$a == conf$b)
  cat(sprintf("%s: %d configurações; P(mesmo estado) = %d/%d\n",
              nm, nrow(conf), mesma, nrow(conf)))
}

p_cela <- function(j, n, k, est) {
  # P(uma cela fixada recebe exatamente j bolas)
  if (est == "MB") return(choose(n, j) * (k - 1)^(n - j) / k^n)
  if (est == "BE")
    return(choose(n - j + k - 2, n - j) / choose(n + k - 1, n))
  if (j == 0) 1 - n / k else if (j == 1) n / k else 0
}

n <- 10; k <- 20
cat(sprintf("\nn = %d bolas, k = %d celas: P(cela 1 tem j bolas)\n",
            n, k))
cat(" j      MB      BE      FD\n")
for (j in 0:4) {
  lin <- sapply(c("MB", "BE", "FD"), function(s) p_cela(j, n, k, s))
  cat(sprintf("%2d", j), sprintf("%8.4f", lin), "\n", sep = "")
}
