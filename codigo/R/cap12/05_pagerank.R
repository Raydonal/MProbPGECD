# Cap. 12: PageRank de uma pequena web de seis páginas.
source("R/comum/gerador.R")
pag <- c("A", "B", "C", "D", "E", "F")
links <- list(A = c("B", "C"), B = c("C", "E"), C = c("A"),
              D = c("A", "C", "E"), E = c("D", "F"), F = character(0))
N <- length(pag); alfa <- 0.85
P <- matrix(0, N, N, dimnames = list(pag, pag))
for (i in pag) {
  if (length(links[[i]]) == 0) P[i, ] <- 1 / N   # página sem saída
  else P[i, links[[i]]] <- 1 / length(links[[i]])
}
G <- alfa * P + (1 - alfa) / N                   # matriz do Google
p <- rep(1 / N, N); it <- 0
repeat {
  novo <- as.vector(p %*% G); it <- it + 1
  if (sum(abs(novo - p)) < 1e-10) break
  p <- novo
}
p <- novo
cat("Método da potência: convergiu em", it, "iterações\n")
entrada <- sapply(pag, function(j) sum(sapply(links, function(l)
  j %in% l)))
tab <- data.frame(pagina = pag, links_recebidos = entrada,
                  PageRank = round(p, 4), row.names = NULL)
print(tab[order(-p), ], row.names = FALSE)
# O surfista aleatório: 100000 cliques
g <- gerador(2027)
n <- 100000; u <- matrix(g$unif(2 * n), n, 2, byrow = TRUE)
x <- 1; visitas <- integer(N)
for (t in 1:n) {
  saida <- links[[x]]
  if (u[t, 1] < alfa && length(saida) > 0) {
    x <- match(saida[floor(u[t, 2] * length(saida)) + 1], pag)
  } else x <- floor(u[t, 2] * N) + 1
  visitas[x] <- visitas[x] + 1
}
cat("\nFrequência de visitas do surfista aleatório:\n")
print(round(setNames(visitas / n, pag), 4))
