"""Cap. 13: Graus no grafo de Erdős-Rényi: da binomial à Poisson."""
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


n, c = 2000, 3.0
p = c / n
g = Gerador(2027)
ar = gnp(n, p, g)
grau = [0] * n
for a, b in ar:
    grau[a] += 1
    grau[b] += 1
print(f"n = {n}, p = c/n com c = {c:g}: {len(ar)} arestas")
print(f"Arestas esperadas: {n * (n - 1) / 2 * p:.1f}")
print(f"Grau médio: {sum(grau) / n:.4f} (teórico {(n - 1) * p:.4f})")
print(f"{'k':>3} {'freq. obs.':>11} {'Bin(n-1,p)':>11} {'Poi(c)':>9}")
dvt, dbp = 0.0, 0.0
kmax = max(grau)
for k in range(kmax + 1):
    obs = grau.count(k) / n
    b = math.comb(n - 1, k) * p**k * (1 - p)**(n - 1 - k)
    po = math.exp(-c) * c**k / math.factorial(k)
    dvt += abs(obs - po)
    dbp += abs(b - po)
    if k <= 10:
        print(f"{k:3d} {obs:11.4f} {b:11.4f} {po:9.4f}")
cauda = 1 - sum(math.exp(-c) * c**k / math.factorial(k)
                for k in range(kmax + 1))
dvt = 0.5 * (dvt + cauda)
print(f"Grau máximo observado: {kmax}")
print(f"VT(empírica, Poi(c)) = {dvt:.4f}")
print(f"VT(Bin, Poi) até k = {kmax}: {0.5 * dbp:.5f}"
      f" (Le Cam: {(n - 1) * p**2:.5f})")
iso = grau.count(0)
print(f"Isolados: {iso} (esperado {n * (1 - p)**(n - 1):.2f})")
