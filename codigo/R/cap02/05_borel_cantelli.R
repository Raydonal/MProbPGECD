# Cap. 2: Borel-Cantelli: quantas vezes ocorrem eventos raros?
source("R/comum/gerador.R")

pad <- function(s, w) paste0(s, strrep(" ", w - nchar(s)))
g <- gerador(2027)
M <- 1000; n <- 2000
k <- 1:n
modelos <- list("p_k = 1/k^2" = 1 / k^2, "p_k = 1/k" = 1 / k)
for (nome in names(modelos)) {
  p <- modelos[[nome]]
  A <- matrix(FALSE, M, n)
  for (j in 1:M) A[j, ] <- g$unif(n) < p
  N <- rowSums(A)
  depois <- mean(apply(A[, 101:n], 1, any))
  cat(nome, "\n", sep = "")
  rot <- c(sprintf("soma p_k (k <= %d)", n),
           sprintf("média de N_n em %d trajet.", M),
           "freq(algum A_k com k > 100)", "cota soma_(k>100) p_k")
  v <- c(sum(p), mean(N), depois, sum(p[101:n]))
  for (i in 1:4) cat(sprintf("  %s= %.4f\n", pad(rot[i], 29), v[i]))
}
