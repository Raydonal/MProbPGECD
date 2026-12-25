"""Cap. 12: Modelos de linguagem como cadeias de Markov."""
# Entropia, perplexidade, temperatura e repetição na decodificação
# gulosa: um modelo de dois símbolos e um de bigramas de Dom Casmurro.
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import re  # noqa: E402
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def estacionaria(P):
    k = P.shape[0]
    A = np.vstack([P.T - np.eye(k), np.ones(k)])
    b = np.zeros(k + 1)
    b[k] = 1
    return np.linalg.lstsq(A, b, rcond=None)[0]


def entropia(P, pi):                 # taxa de entropia (nats)
    L = np.where(P > 0, np.log(np.where(P > 0, P, 1)), 0)
    return -np.sum(pi[:, None] * P * L)


def temperatura(P, tau):
    Q = np.where(P > 0, P, 0) ** (1 / tau)
    return Q / Q.sum(axis=1, keepdims=True)


# 1) Modelo de dois símbolos {a, b}
P = np.array([[0.8, 0.2], [0.6, 0.4]])
print("Modelo de dois simbolos: p(b|a) = 0,2, p(a|b) = 0,6")
for tau in (1.0, 0.5, 2.0):
    Pt = temperatura(P, tau)
    pi = estacionaria(Pt)
    H = entropia(Pt, pi)
    print(f"tau = {tau:3.1f}: p(b|a) = {Pt[0, 1]:.4f}, "
          f"p(b|b) = {Pt[1, 1]:.4f}, pi_a = {pi[0]:.4f}")
    print(f"          H = {H:.4f} nats, "
          f"perplexidade = {np.exp(H):.4f}")
pi = estacionaria(P)
hq = -np.sum(pi * np.log(pi))
print(f"Entropia cruzada do modelo sem contexto: {hq:.4f} nats")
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
palavras = re.findall("[a-záéíóúâêôãõçà]+", texto.lower())
voc = list(dict.fromkeys(palavras))          # ordem de 1a aparição
ind = {w: i for i, w in enumerate(voc)}
V = len(voc)
w = [ind[x] for x in palavras] + [ind[palavras[0]]]   # circular
C = np.zeros((V, V))
for t in range(len(w) - 1):
    C[w[t], w[t + 1]] += 1
P = C / C.sum(axis=1, keepdims=True)
freq = C.sum(axis=1) / C.sum()
pi = estacionaria(P)
print(f"\nDom Casmurro: {len(palavras)} palavras, {V} distintas")
ok = np.max(np.abs(pi - freq)) < 1e-10
print("pi = frequencia das palavras (ate 1e-10):",
      "sim" if ok else "nao")
H = entropia(P, pi)
print(f"Taxa de entropia: {H:.4f} nats; "
      f"perplexidade = {np.exp(H):.3f}")
print(f"(sem contexto: perplexidade = "
      f"{np.exp(-np.sum(freq * np.log(freq))):.1f})")
# Teorema ergódico: -(1/n) log p(W_1..W_n) -> H
g = Gerador(2027)
n = 20000
u = g.unif(n)
F = np.cumsum(P, axis=1)
x = ind["dom"]
soma = 0.0
for t in range(n):
    y = min(int(np.sum(F[x] <= u[t])), V - 1)
    soma -= np.log(P[x, y])
    x = y
print(f"-(1/n) log p, n = {n}: {soma / n:.4f}")
# Gulosa: a mais frequente; empate: a que aparece antes no texto
x = ind["dom"]
visto = {}
seq = []
while x not in visto:
    visto[x] = len(seq)
    seq.append(x)
    x = int(np.argmax(C[x]))
ini = visto[x]
print(f"\nGulosa a partir de 'dom': transiente {ini}, "
      f"periodo {len(seq) - ini}")
print("ciclo:", " ".join(voc[k] for k in seq[ini:]))
