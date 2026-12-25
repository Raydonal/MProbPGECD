"""Cap. 12: Texto gerado por cadeia de Markov (Machado de Assis)."""
# Como Markov fez com Eugênio Onêguin (1913), agora com o início de
# Dom Casmurro (1899, domínio público).
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import re  # noqa: E402
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

texto = " ".join([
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
])
s = texto.lower()
palavras = re.findall("[a-záéíóúâêôãõçà]+", s)
print("Palavras no trecho:", len(palavras))
# 1) A análise de Markov: vogal (V) ou consoante (C)
letras = list("".join(palavras))
vog = np.array([c in "aeiouáéíóúâêôãõà" for c in letras])
print("Letras:", len(letras))
print(f"Fração de vogais          : {vog.mean():.3f}")
a, b = vog[:-1], vog[1:]
pVV, pVC = b[a].mean(), b[~a].mean()
print(f"P(vogal | vogal)          : {pVV:.3f}")
print(f"P(vogal | consoante)      : {pVC:.3f}")
print(f"Estacionária pVC/(1-pVV+pVC): {pVC / (1 - pVV + pVC):.3f}")
g = Gerador(2027)


def quebra(v, larg=66):                      # quebra de linha simples
    linha = ""
    for w in v:
        if not linha:
            linha = w
        elif len(linha) + 1 + len(w) <= larg:
            linha = linha + " " + w
        else:
            print(linha)
            linha = w
    print(linha)


# 2) Cadeia de ordem 2 nas letras (estado = duas últimas letras)
ch = list(" ".join(palavras))
ch = ch + [" "] + ch[:2]                     # texto circular
suc = {}
for k in range(len(ch) - 2):
    suc.setdefault(ch[k] + ch[k + 1], []).append(ch[k + 2])
estado = ["d", "o"]
saida = list(estado)
u = g.unif(300)
for t in range(300):
    op = suc[estado[0] + estado[1]]
    prox = op[int(u[t] * len(op))]
    saida.append(prox)
    estado = [estado[1], prox]
print("\nLetras, ordem 2:")
quebra([p for p in "".join(saida).split(" ")])
# 3) Cadeia nas palavras (bigramas)
w = palavras + [palavras[0]]                 # texto circular
sucw = {}
for k in range(len(w) - 1):
    sucw.setdefault(w[k], []).append(w[k + 1])
atual = "dom"
frase = [atual]
u = g.unif(40)
for t in range(40):
    op = sucw[atual]
    atual = op[int(u[t] * len(op))]
    frase.append(atual)
print("\nPalavras, bigramas:")
quebra(frase)
