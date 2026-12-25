"""Cap. 3: Regra do produto, entropia cruzada e perplexidade."""
import sys
from math import exp, log
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from comum.gerador import Gerador  # noqa: E402

V = ["o", "gato", "cão", "dorme", "come", "fim"]
P = {  # P(próximo | anterior), linhas na ordem de V
    "início": [0.8, 0.1, 0.1, 0.0, 0.0, 0.0],
    "o":      [0.0, 0.5, 0.5, 0.0, 0.0, 0.0],
    "gato":   [0.0, 0.0, 0.0, 0.6, 0.3, 0.1],
    "cão":    [0.0, 0.0, 0.0, 0.3, 0.6, 0.1],
    "dorme":  [0.3, 0.0, 0.0, 0.0, 0.0, 0.7],
    "come":   [0.5, 0.0, 0.0, 0.0, 0.0, 0.5],
}


def prob_texto(w, modelo):
    ant, pr = "início", 1.0
    for x in w:
        pr *= modelo[ant][V.index(x)]
        ant = x
    return pr


w = ["o", "gato", "come", "fim"]
pw = prob_texto(w, P)
print("1. Texto 'o gato come fim' pela regra do produto")
print(f"P = 0,8 x 0,5 x 0,3 x 0,5 = {pw:.4f}")
print(f"perda média = -ln(P)/4 = {-log(pw) / 4:.4f}")
print(f"perplexidade = P^(-1/4) = {pw ** (-1 / 4):.4f}")
print(f"modelo uniforme: perplexidade = {len(V)}")


def gerar(g, ntextos):
    textos = []
    for _ in range(ntextos):
        ant, t = "início", []
        while ant != "fim":
            u, acum = g.unif(1)[0], 0.0
            for j, pj in enumerate(P[ant]):
                acum += pj
                if u < acum:
                    break
            ant = V[j]
            t.append(ant)
        textos.append(t)
    return textos


g = Gerador(2027)
treino, teste = gerar(g, 1000), gerar(g, 1000)
ntr = sum(len(t) for t in treino)
nte = sum(len(t) for t in teste)
print(f"\n2. Corpus simulado: treino {ntr} e teste {nte} símbolos")
cont = {x: 0 for x in V}
big = {a: {x: 0 for x in V} for a in P}
for t in treino:
    ant = "início"
    for x in t:
        cont[x] += 1
        big[ant][x] += 1
        ant = x
uni = {x: cont[x] / ntr for x in V}
est = {a: [big[a][x] / max(1, sum(big[a].values())) for x in V]
       for a in P}


def perda(modelo):
    s = 0.0
    for t in teste:
        ant = "início"
        for x in t:
            s -= log(modelo(ant, x))
            ant = x
    return s / nte


mods = [("bigramas verdadeiro", lambda a, x: P[a][V.index(x)]),
        ("bigramas estimado", lambda a, x: est[a][V.index(x)]),
        ("unigramas estimado", lambda a, x: uni[x]),
        ("uniforme", lambda a, x: 1 / len(V))]
print("modelo                perda média   perplexidade")
for nome, m in mods:
    h = perda(m)
    print(f"{nome:20s} {h:12.4f} {exp(h):14.4f}")
