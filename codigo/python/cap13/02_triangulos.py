"""Cap. 13: Triângulos em G(n, c/n): limiar e limite de Poisson."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import math  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def gnp(n, p, g):
    """G(n, p) por saltos geométricos (Batagelj-Brandes)."""
    arestas = []
    lp = math.log(1 - p)
    v, w = 1, -1
    while v < n:
        w += 1 + math.floor(math.log(g.unif(1)[0]) / lp)
        while w >= v and v < n:
            w -= v
            v += 1
        if v < n:
            arestas.append((v, w))
    return arestas


def triangulos(n, ar):
    viz = [set() for _ in range(n)]
    for a, b in ar:
        viz[a].add(b)
        viz[b].add(a)
    return sum(len(viz[a] & viz[b]) for a, b in ar) // 3


n, R = 500, 400
g = Gerador(2027)
print(f"n = {n}, {R} grafos por valor de c; p = c/n")
print(f"{'c':>4} {'E T':>7} {'média':>7} {'var.':>7}"
      f" {'P(T=0)':>8} {'e^(-ET)':>8}")
for c in [0.5, 1.0, 2.0, 3.0]:
    p = c / n
    t = [triangulos(n, gnp(n, p, g)) for _ in range(R)]
    lam = math.comb(n, 3) * p**3
    m = sum(t) / R
    v = sum((x - m)**2 for x in t) / (R - 1)
    z = t.count(0) / R
    print(f"{c:4.1f} {lam:7.4f} {m:7.4f} {v:7.4f}"
          f" {z:8.4f} {math.exp(-lam):8.4f}")
print("Limite: T converge em distribuição para Poi(c^3/6)")
