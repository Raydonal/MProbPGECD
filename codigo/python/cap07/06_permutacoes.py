"""Cap. 7: Método dos indicadores: permutações e grafos."""
import sys
from math import comb
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
n, R = 52, 20000
fixos = np.zeros(R)
ciclos = np.zeros(R)
for r in range(R):
    p = list(range(n))
    u = g.unif(n - 1)
    for t, i in enumerate(range(n - 1, 0, -1)):
        j = int(u[t] * (i + 1))
        p[i], p[j] = p[j], p[i]
    fixos[r] = sum(p[i] == i for i in range(n))
    visto = [False] * n
    c = 0
    for i in range(n):
        if not visto[i]:
            c += 1
            j = i
            while not visto[j]:
                visto[j] = True
                j = p[j]
    ciclos[r] = c
H = sum(1 / k for k in range(1, n + 1))
H2 = sum(1 / k ** 2 for k in range(1, n + 1))
print(f"Baralho embaralhado (n = {n}), {R} repetições")
print(f"Pontos fixos: média {fixos.mean():.4f} (teoria 1), "
      f"var {fixos.var():.4f} (teoria 1)")
print(f"Ciclos: média {ciclos.mean():.4f} (teoria H_n = {H:.4f})")
print(f"        var   {ciclos.var():.4f} "
      f"(teoria {H - H2:.4f})")

# Grafo aleatório G(n, p): triângulos e vértices isolados
m, q, Rg = 30, 0.1, 2000
tri = np.zeros(Rg)
iso = np.zeros(Rg)
iu = np.triu_indices(m, 1)
for r in range(Rg):
    A = np.zeros((m, m))
    A[iu] = (g.unif(len(iu[0])) < q) * 1.0
    A = A + A.T
    tri[r] = np.trace(A @ A @ A) / 6
    iso[r] = np.sum(A.sum(axis=1) == 0)
print(f"\nG({m}, {q}), {Rg} grafos")
print(f"Triângulos: média {tri.mean():.3f} "
      f"(teoria {comb(m, 3) * q ** 3:.3f})")
print(f"Isolados:   média {iso.mean():.3f} "
      f"(teoria {m * (1 - q) ** (m - 1):.3f})")
