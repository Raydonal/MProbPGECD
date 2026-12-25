# Cap. 4: Calibração de previsões com a transformada integral.
source("R/comum/gerador.R")
n_cal <- 2000; n_tes <- 2000
n <- n_cal + n_tes
g <- gerador(2027)
x <- g$unif(n)                      # atributo
z <- g$normal(n)
mu <- 2 * x; s <- 0.5 + x           # Y | x ~ N(2x, (0,5 + x)^2)
y <- mu + s * z
vA <- pnorm((y - mu) / s)           # modelo A: correto
vB <- pnorm((y - mu) / 0.5)         # modelo B: desvio fixo 0,5
cal <- 1:n_cal; tes <- (n_cal + 1):n
decis <- function(v) tabulate(pmin(floor(10 * v), 9) + 1, nbins = 10)
cat(sprintf("Amostra de teste: %d previsões (esperado 200/decil)\n",
            n_tes))
cat("Decis do PIT, modelo A:", decis(vA[tes]), "\n")
cat("Decis do PIT, modelo B:", decis(vB[tes]), "\n")
covA <- mean(vA[tes] >= 0.05 & vA[tes] <= 0.95)
covB <- mean(vB[tes] >= 0.05 & vB[tes] <= 0.95)
cat(sprintf("Cobertura do intervalo de 90%%: A = %.4f; B = %.4f\n",
            covA, covB))
# cobertura teórica de B: média em x de 2 Phi(0,5 z_0,95 / s) - 1
xs <- (0:99999 + 0.5) / 100000
teo <- mean(2 * pnorm(0.5 * qnorm(0.95) / (0.5 + xs)) - 1)
cat(sprintf("Cobertura teórica de B = %.4f\n", teo))
# recalibração conformal de B com os PIT da amostra de calibração
v <- sort(vB[cal])
k_lo <- floor((n_cal + 1) * 0.05)
k_hi <- ceiling((n_cal + 1) * 0.95)
q_lo <- v[k_lo]; q_hi <- v[k_hi]
cat(sprintf("Postos k = %d e %d; quantis do PIT: %.5f e %.5f\n",
            k_lo, k_hi, q_lo, q_hi))
covR <- mean(vB[tes] >= q_lo & vB[tes] <= q_hi)
cat(sprintf("Cobertura de B recalibrado no teste = %.4f\n", covR))
largA <- mean(2 * qnorm(0.95) * s[tes])
largR <- 0.5 * (qnorm(q_hi) - qnorm(q_lo))
cat(sprintf("Largura média: A = %.3f; B recalibrado = %.3f\n",
            largA, largR))
ok <- vB[tes] >= q_lo & vB[tes] <= q_hi
xt <- x[tes]
c1 <- mean(ok[xt < 0.5]); c2 <- mean(ok[xt >= 0.5])
cat(sprintf("Cobertura de B recalibrado: x < 0,5: %.4f;", c1),
    sprintf("x >= 0,5: %.4f\n", c2))
