# Cap. 2: Sigma-álgebra gerada e a importância do pi-sistema.

omega <- 1:4
# conjuntos representados como vetores lógicos de tamanho 4
chave <- function(a) paste(as.integer(a), collapse = "")
sigma <- function(classe) {
  S <- list(rep(FALSE, 4), rep(TRUE, 4))
  for (c in classe) S <- c(S, list(omega %in% c))
  S <- S[!duplicated(sapply(S, chave))]
  repeat {
    novos <- lapply(S, `!`)
    for (i in seq_along(S)) for (j in seq_along(S))
      novos <- c(novos, list(S[[i]] | S[[j]]))
    todos <- c(S, novos)
    todos <- todos[!duplicated(sapply(todos, chave))]
    if (length(todos) == length(S)) return(S)
    S <- todos
  }
}
mostra <- function(a)
  paste0("{", paste(omega[a], collapse = ","), "}")
fr <- function(q) {             # q = probabilidade em quartos
  if (q == 0) return("0")
  d <- 4; while (q %% 2 == 0 && d > 1) { q <- q / 2; d <- d / 2 }
  if (d == 1) as.character(q) else paste0(q, "/", d)
}
C <- list(c(1, 2), c(1, 3))
S <- sigma(C)
cat(sprintf("C = %s, %s;  |sigma(C)| = %d\n",
            mostra(omega %in% C[[1]]), mostra(omega %in% C[[2]]),
            length(S)))
eh_pi <- any(sapply(C, function(c)
  setequal(c, intersect(C[[1]], C[[2]]))))
cat(sprintf("C é pi-sistema? %s\n", if (eh_pi) "sim" else "não"))
P1 <- c(1, 1, 1, 1)             # em quartos
P2 <- c(0, 2, 2, 0)
prob <- function(P, a) sum(P[a])
for (c in C) {
  a <- omega %in% c
  cat(sprintf("P1%s = %s, P2%s = %s\n", mostra(a), fr(prob(P1, a)),
              mostra(a), fr(prob(P2, a))))
}
difere <- function(a) prob(P1, a) != prob(P2, a)
dif <- sapply(Filter(difere, S), mostra)
dif <- dif[order(nchar(dif), dif)]
cat(sprintf("eventos de sigma(C) em que P1 e P2 diferem: %d\n",
            length(dif)))
cat(paste(dif, collapse = " "), "\n", sep = "")
a1 <- omega == 1
cat(sprintf("P1{1} = %s, P2{1} = %s: ", fr(prob(P1, a1)),
            fr(prob(P2, a1))),
    "{1} na classe (pi-sistema) os separa\n", sep = "")
