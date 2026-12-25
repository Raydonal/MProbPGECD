# Cap. 7: Entropia cruzada, perplexidade e máxima verossimilhança.
source("R/comum/gerador.R")
q <- c(1/2, 1/4, 1/8, 1/8)  # lei verdadeira dos símbolos a, b, c, d
modelos <- list(uniforme = rep(1/4, 4), outro = c(0.4, 0.3, 0.2, 0.1),
                verdadeiro = q)
H <- -sum(q * log(q))
cat(sprintf("Entropia H(q) = %.4f nats = %.4f bits; exp(H) = %.4f\n",
            H, H / log(2), exp(H)))
cat("Modelo       H(q,p)   KL(q||p)  perplexidade\n")
for (nm in names(modelos)) {
  p <- modelos[[nm]]
  ce <- -sum(q * log(p))
  cat(sprintf("%-11s %7.4f %9.4f %12.4f\n", nm, ce, ce - H, exp(ce)))
}
g <- gerador(2027)
sorteia <- function(n) findInterval(g$unif(n), cumsum(q)) + 1
treino <- sorteia(1000); teste <- sorteia(1000)
freq <- tabulate(treino, 4) / 1000
cat(sprintf("\nFrequências no treino (n = 1000): %s\n",
            paste(sprintf("%.3f", freq), collapse = " ")))
modelos$emv <- freq
ce_emp <- function(p, x) -mean(log(p[x]))
cat("Entropia cruzada empírica   treino    teste  (perplexidade)\n")
for (nm in names(modelos)) {
  a <- ce_emp(modelos[[nm]], treino); b <- ce_emp(modelos[[nm]], teste)
  cat(sprintf("%-11s %21.4f %8.4f  (%.4f)\n", nm, a, b, exp(b)))
}
