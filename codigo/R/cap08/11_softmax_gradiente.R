# Cap. 8: Gradiente e hessiana da entropia cruzada com softmax.
u <- c(2, 1, 0, -1); y <- 2
A <- function(u) log(sum(exp(u)))  # log-soma-exp
p <- exp(u - A(u))
perda <- function(u) A(u) - u[y]
cat(sprintf("p = softmax(u) = %s\n",
            paste(sprintf("%.4f", p), collapse = " ")))
cat(sprintf("perda = -log p_y = %.4f (y = %d)\n", perda(u), y))
ey <- as.numeric(seq_along(u) == y)
cat(sprintf("gradiente p - e_y = %s\n",
            paste(sprintf("%.4f", p - ey), collapse = " ")))
h <- 1e-6
num <- sapply(seq_along(u), function(j) {
  e <- as.numeric(seq_along(u) == j) * h
  (perda(u + e) - perda(u - e)) / (2 * h)
})
cat(sprintf("diferenças finitas  = %s\n",
            paste(sprintf("%.4f", num), collapse = " ")))
Hs <- diag(p) - p %*% t(p)
ev <- sort(eigen(Hs, symmetric = TRUE)$values)
ev[abs(ev) < 1e-12] <- 0
cat(sprintf("autovalores de diag(p) - p p' = %s\n",
            paste(sprintf("%.4f", ev), collapse = " ")))
cat(sprintf("Hessiana vezes (1,1,1,1): %s\n",
            paste(sprintf("%.4f", abs(Hs %*% rep(1, 4))),
                  collapse = " ")))
