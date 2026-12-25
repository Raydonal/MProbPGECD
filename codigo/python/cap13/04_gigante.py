"""Cap. 13: A componente gigante de G(n, c/n)."""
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



def componentes(n, ar):
    """Tamanhos das componentes (união-busca)."""
    pai = list(range(n))

    def raiz(x):
        while pai[x] != x:
            pai[x] = pai[pai[x]]
            x = pai[x]
        return x
    for a, b in ar:
        ra, rb = raiz(a), raiz(b)
        if ra != rb:
            pai[ra] = rb
    tam = {}
    for x in range(n):
        r = raiz(x)
        tam[r] = tam.get(r, 0) + 1
    return sorted(tam.values(), reverse=True)


def rho(c):
    """Maior solução de r = 1 - exp(-c r) (sobrevivência do GW)."""
    if c <= 1:
        return 0.0
    r = 1.0
    for _ in range(2000):
        r = 1 - math.exp(-c * r)
    return r


n, R = 10000, 10
g = Gerador(2027)
print(f"n = {n}, {R} grafos por valor de c; p = c/n")
print(f"{'c':>4} {'rho(c)':>7} {'L1/n':>7} {'L2/n':>7} {'L1':>6}"
      f" {'L2':>5} {'log(n)/I':>9}")
pequenas = None
for c in [0.5, 0.8, 1.2, 1.5, 2.0, 3.0]:
    L1 = L2 = 0
    for r in range(R):
        tam = componentes(n, gnp(n, c / n, g))
        L1 += tam[0]
        L2 += tam[1]
        if c == 2.0 and r == 0:
            pequenas = tam
    i_c = c - 1 - math.log(c)
    print(f"{c:4.1f} {rho(c):7.4f} {L1 / R / n:7.4f}"
          f" {L2 / R / n:7.4f} {L1 / R:6.0f} {L2 / R:5.1f}"
          f" {math.log(n) / i_c:9.1f}")
c = 2.0
print(f"c = {c:g}, um grafo: fração de vértices em componentes")
print("de tamanho k versus a lei de Borel do GW Poi(c)")
print(f"{'k':>3} {'k N_k/n':>8} {'P(T=k)':>8}")
ac_o = ac_t = 0.0
for k in range(1, 7):
    o = k * pequenas.count(k) / n
    t = math.exp(-c * k) * (c * k)**(k - 1) / math.factorial(k)
    ac_o += o
    ac_t += t
    print(f"{k:3d} {o:8.4f} {t:8.4f}")
print(f"soma k <= 6: {ac_o:.4f} (Borel: {ac_t:.4f};"
      f" 1 - rho = {1 - rho(c):.4f})")
