# Cap. 12: Modelos de linguagem como cadeias de Markov.
# Entropia, perplexidade, temperatura e repetição na decodificação
# gulosa: um modelo de dois símbolos e um de bigramas de Dom Casmurro.
source("R/comum/gerador.R")
estacionaria <- function(P) {
  k <- nrow(P)
  A <- rbind(t(P) - diag(k), rep(1, k))
  as.vector(qr.solve(A, c(rep(0, k), 1)))
}
entropia <- function(P, pi) {                # taxa de entropia (nats)
  L <- ifelse(P > 0, log(ifelse(P > 0, P, 1)), 0)
  -sum(pi * P * L)
}
temperatura <- function(P, tau) {
  Q <- P^(1 / tau)
  Q / rowSums(Q)
}
# 1) Modelo de dois símbolos {a, b}
P <- matrix(c(0.8, 0.2, 0.6, 0.4), 2, byrow = TRUE)
cat("Modelo de dois simbolos: p(b|a) = 0,2, p(a|b) = 0,6\n")
for (tau in c(1, 0.5, 2)) {
  Pt <- temperatura(P, tau)
  pi <- estacionaria(Pt)
  H <- entropia(Pt, pi)
  cat(sprintf(paste0("tau = %3.1f: p(b|a) = %.4f, p(b|b) = %.4f, ",
                     "pi_a = %.4f\n"),
              tau, Pt[1, 2], Pt[2, 2], pi[1]))
  cat(sprintf("          H = %.4f nats, perplexidade = %.4f\n",
              H, exp(H)))
}
pi <- estacionaria(P)
cat(sprintf("Entropia cruzada do modelo sem contexto: %.4f nats\n",
            -sum(pi * log(pi))))
texto <- paste(c(
    "Uma noite destas, vindo da cidade para o Engenho Novo,",
    "encontrei no trem da Central um rapaz aqui do bairro, que",
    "eu conheço de vista e de chapéu. Cumprimentou-me, sentou-",
    "se ao pé de mim, falou da lua e dos ministros, e acabou",
    "recitando-me versos. A viagem era curta, e os versos pode",
    "ser que não fossem inteiramente maus. Sucedeu, porém, que,",
    "como eu estava cansado, fechei os olhos três ou quatro",
    "vezes; tanto bastou para que ele interrompesse a leitura e",
    "metesse os versos no bolso. Continue, disse eu acordando.",
    "Já acabei, murmurou ele. São muito bonitos. Vi-lhe fazer",
    "um gesto para tirá-los outra vez do bolso, mas não passou",
    "do gesto; estava amuado. No dia seguinte entrou a dizer de",
    "mim nomes feios, e acabou alcunhando-me Dom Casmurro. Os",
    "vizinhos, que não gostam dos meus hábitos reclusos e",
    "calados, deram curso à alcunha, que afinal pegou. Nem por",
    "isso me zanguei. Contei a anedota aos amigos da cidade, e",
    "eles, por graça, chamam-me assim, alguns em bilhetes: Dom",
    "Casmurro, domingo vou jantar com você. Vou para",
    "Petrópolis, Dom Casmurro; a casa é a mesma da Renânia; vê",
    "se deixas essa caverna do Engenho Novo, e vai lá passar",
    "uns quinze dias comigo. Meu caro Dom Casmurro, não cuide",
    "que o dispenso do teatro amanhã; venha e dormirá aqui na",
    "cidade; dou-lhe camarote, dou-lhe chá, dou-lhe cama; só",
    "não lhe dou moça. Não consultes dicionários. Casmurro não",
    "está aqui no sentido que eles lhe dão, mas no que lhe pôs",
    "o vulgo de homem calado e metido consigo. Dom veio por",
    "ironia, para atribuir-me fumos de fidalgo. Tudo por estar",
    "cochilando! Também não achei melhor título para a minha",
    "narração; se não tiver outro daqui até ao fim do livro,",
    "vai este mesmo. O meu poeta do trem ficará sabendo que não",
    "lhe guardo rancor. E com pequeno esforço, sendo o título",
    "seu, poderá cuidar que a obra é sua. Há livros que apenas",
    "terão isso dos seus autores; alguns nem tanto."
), collapse = " ")
s <- tolower(texto)
palavras <- regmatches(s, gregexpr("[a-záéíóúâêôãõçà]+", s))[[1]]
voc <- unique(palavras)                      # ordem de 1a aparição
V <- length(voc)
w <- c(match(palavras, voc), match(palavras[1], voc))   # circular
C <- matrix(0, V, V)
for (t in seq_len(length(w) - 1))
  C[w[t], w[t + 1]] <- C[w[t], w[t + 1]] + 1
P <- C / rowSums(C)
freq <- rowSums(C) / sum(C)
pi <- estacionaria(P)
cat(sprintf("\nDom Casmurro: %d palavras, %d distintas\n",
            length(palavras), V))
ok <- max(abs(pi - freq)) < 1e-10
cat("pi = frequencia das palavras (ate 1e-10):",
    if (ok) "sim\n" else "nao\n")
H <- entropia(P, pi)
cat(sprintf("Taxa de entropia: %.4f nats; perplexidade = %.3f\n",
            H, exp(H)))
cat(sprintf("(sem contexto: perplexidade = %.1f)\n",
            exp(-sum(freq * log(freq)))))
# Teorema ergódico: -(1/n) log p(W_1..W_n) -> H
g <- gerador(2027)
n <- 20000
u <- g$unif(n)
F <- t(apply(P, 1, cumsum))
x <- match("dom", voc); soma <- 0
for (t in 1:n) {
  y <- min(sum(F[x, ] <= u[t]), V - 1) + 1
  soma <- soma - log(P[x, y])
  x <- y
}
cat(sprintf("-(1/n) log p, n = %d: %.4f\n", n, soma / n))
# Gulosa: a mais frequente; empate: a que aparece antes no texto
x <- match("dom", voc); seq <- integer(0)
while (!(x %in% seq)) {
  seq <- c(seq, x)
  x <- which.max(C[x, ])
}
ini <- match(x, seq) - 1
cat(sprintf("\nGulosa a partir de 'dom': transiente %d, periodo %d\n",
            ini, length(seq) - ini))
cat("ciclo:", paste(voc[seq[(ini + 1):length(seq)]], collapse = " "))
cat("\n")
