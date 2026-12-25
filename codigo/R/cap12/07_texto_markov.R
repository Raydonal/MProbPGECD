# Cap. 12: Texto gerado por cadeia de Markov (Machado de Assis).
# Como Markov fez com Eugênio Onêguin (1913), agora com o início de
# Dom Casmurro (1899, domínio público).
source("R/comum/gerador.R")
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
palavras <- regmatches(s, gregexpr("[a-záéíóúâêôãõçà]+", s,
                                   perl = TRUE))[[1]]
cat("Palavras no trecho: ", length(palavras), "\n", sep = "")
# 1) A análise de Markov: vogal (V) ou consoante (C)
letras <- strsplit(paste(palavras, collapse = ""), "")[[1]]
vog <- letras %in% strsplit("aeiouáéíóúâêôãõà", "")[[1]]
cat("Letras: ", length(letras), "\n", sep = "")
cat(sprintf("Fração de vogais          : %.3f\n", mean(vog)))
a <- vog[-length(vog)]; b <- vog[-1]
pVV <- mean(b[a]); pVC <- mean(b[!a])
cat(sprintf("P(vogal | vogal)          : %.3f\n", pVV))
cat(sprintf("P(vogal | consoante)      : %.3f\n", pVC))
cat(sprintf("Estacionária pVC/(1-pVV+pVC): %.3f\n",
            pVC / (1 - pVV + pVC)))
g <- gerador(2027)
quebra <- function(v, larg = 66) {           # quebra de linha simples
  linha <- ""
  for (w in v) {
    if (nchar(linha) == 0) linha <- w
    else if (nchar(linha) + 1 + nchar(w) <= larg)
      linha <- paste(linha, w)
    else { cat(linha, "\n", sep = ""); linha <- w }
  }
  cat(linha, "\n", sep = "")
}
# 2) Cadeia de ordem 2 nas letras (estado = duas últimas letras)
ch <- strsplit(paste(palavras, collapse = " "), "")[[1]]
ch <- c(ch, " ", ch[1:2])  # texto circular
suc <- list()
for (k in 1:(length(ch) - 2)) {
  chave <- paste0(ch[k], ch[k + 1])
  suc[[chave]] <- c(suc[[chave]], ch[k + 2])
}
estado <- c("d", "o"); saida <- estado; u <- g$unif(300)
for (t in 1:300) {
  op <- suc[[paste0(estado[1], estado[2])]]
  prox <- op[floor(u[t] * length(op)) + 1]
  saida <- c(saida, prox); estado <- c(estado[2], prox)
}
cat("\nLetras, ordem 2:\n")
quebra(strsplit(paste(saida, collapse = ""), " ")[[1]])
# 3) Cadeia nas palavras (bigramas)
w <- c(palavras, palavras[1])                # texto circular
sucw <- list()
for (k in 1:(length(w) - 1))
  sucw[[w[k]]] <- c(sucw[[w[k]]], w[k + 1])
atual <- "dom"; frase <- atual; u <- g$unif(40)
for (t in 1:40) {
  op <- sucw[[atual]]
  atual <- op[floor(u[t] * length(op)) + 1]; frase <- c(frase, atual)
}
cat("\nPalavras, bigramas:\n")
quebra(frase)
