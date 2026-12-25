# Cap. 11: n = 30 não é mágico: cobertura do intervalo t.
source("R/comum/gerador.R")
g <- gerador(2027)
R <- 5000
cat("IC t de 95% para a media\n")
cat("Modelo        n   cobertura    IC < mu   IC > mu\n")
for (nome in c("Normal", "Exp(1)", "LogN(0;1,5)")) {
  for (n in c(10, 30, 200)) {
    if (nome == "Normal") {
      x <- matrix(g$normal(R * n), R, n, byrow = TRUE); mu <- 0
    } else if (nome == "Exp(1)") {
      x <- matrix(-log(g$unif(R * n)), R, n, byrow = TRUE); mu <- 1
    } else {
      x <- matrix(exp(1.5 * g$normal(R * n)), R, n, byrow = TRUE)
      mu <- exp(1.5^2 / 2)
    }
    m <- rowMeans(x)
    s <- apply(x, 1, sd)
    h <- qt(0.975, n - 1) * s / sqrt(n)
    esq <- mean(m + h < mu)
    dir <- mean(m - h > mu)
    cat(sprintf("%-12s%4d%11.3f%11.3f%11.3f\n", nome, n,
                1 - esq - dir, esq, dir))
  }
}
