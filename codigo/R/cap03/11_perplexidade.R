# Cap. 3: Regra do produto, entropia cruzada e perplexidade.
source("R/comum/gerador.R")

V <- c("o", "gato", "cão", "dorme", "come", "fim")
P <- rbind(  # P(próximo | anterior), colunas na ordem de V
  "início" = c(0.8, 0.1, 0.1, 0.0, 0.0, 0.0),
  "o"      = c(0.0, 0.5, 0.5, 0.0, 0.0, 0.0),
  "gato"   = c(0.0, 0.0, 0.0, 0.6, 0.3, 0.1),
  "cão"    = c(0.0, 0.0, 0.0, 0.3, 0.6, 0.1),
  "dorme"  = c(0.3, 0.0, 0.0, 0.0, 0.0, 0.7),
  "come"   = c(0.5, 0.0, 0.0, 0.0, 0.0, 0.5))
colnames(P) <- V

prob_texto <- function(w) {
  ant <- "início"; pr <- 1
  for (x in w) { pr <- pr * P[ant, x]; ant <- x }
  pr
}

w <- c("o", "gato", "come", "fim")
pw <- prob_texto(w)
cat("1. Texto 'o gato come fim' pela regra do produto\n")
cat(sprintf("P = 0,8 x 0,5 x 0,3 x 0,5 = %.4f\n", pw))
cat(sprintf("perda média = -ln(P)/4 = %.4f\n", -log(pw) / 4))
cat(sprintf("perplexidade = P^(-1/4) = %.4f\n", pw^(-1 / 4)))
cat(sprintf("modelo uniforme: perplexidade = %d\n", length(V)))

gerar <- function(g, ntextos) {
  textos <- vector("list", ntextos)
  for (i in seq_len(ntextos)) {
    ant <- "início"; t <- character(0)
    while (ant != "fim") {
      u <- g$unif(1); acum <- 0
      for (j in seq_along(V)) {
        acum <- acum + P[ant, j]
        if (u < acum) break
      }
      ant <- V[j]
      t <- c(t, ant)
    }
    textos[[i]] <- t
  }
  textos
}

g <- gerador(2027)
treino <- gerar(g, 1000); teste <- gerar(g, 1000)
ntr <- sum(lengths(treino)); nte <- sum(lengths(teste))
cat(sprintf("\n2. Corpus simulado: treino %d e teste %d símbolos\n",
            ntr, nte))
big <- matrix(0, nrow(P), length(V), dimnames = dimnames(P))
for (t in treino) {
  ant <- "início"
  for (x in t) { big[ant, x] <- big[ant, x] + 1; ant <- x }
}
uni <- colSums(big) / ntr
est <- big / pmax(1, rowSums(big))

perda <- function(modelo) {
  s <- 0
  for (t in teste) {
    ant <- "início"
    for (x in t) { s <- s - log(modelo(ant, x)); ant <- x }
  }
  s / nte
}

mods <- list(
  "bigramas verdadeiro" = function(a, x) P[a, x],
  "bigramas estimado" = function(a, x) est[a, x],
  "unigramas estimado" = function(a, x) uni[[x]],
  "uniforme" = function(a, x) 1 / length(V))
cat("modelo                perda média   perplexidade\n")
for (nome in names(mods)) {
  h <- perda(mods[[nome]])
  cat(sprintf("%-20s %12.4f %14.4f\n", nome, h, exp(h)))
}
