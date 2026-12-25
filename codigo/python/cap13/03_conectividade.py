"""Cap. 13: Conectividade de G(n, p) perto de p = log(n)/n."""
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


n, R = 500, 200
g = Gerador(2027)
print(f"n = {n}, {R} grafos por valor de c; p = (log n + c)/n")
print(f"{'c':>3} {'P(con.)':>8} {'P(X=0)':>8} {'e^-e^-c':>8}"
      f" {'E X':>6} {'média X':>8} {'outros':>6}")
for c in [-1.0, 0.0, 1.0, 2.0]:
    p = (math.log(n) + c) / n
    con = iso0 = soma = outros = 0
    for _ in range(R):
        tam = componentes(n, gnp(n, p, g))
        x = tam.count(1)
        con += len(tam) == 1
        iso0 += x == 0
        soma += x
        outros += len(tam) > 1 and x == 0
    print(f"{c:3.0f} {con / R:8.3f} {iso0 / R:8.3f}"
          f" {math.exp(-math.exp(-c)):8.3f}"
          f" {n * (1 - p)**(n - 1):6.3f} {soma / R:8.3f}"
          f" {outros:6d}")
print("outros: desconexos sem vértice isolado")
