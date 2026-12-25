"""Cap. 2: Maldição da dimensionalidade: a bola dentro do cubo."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import math  # noqa: E402
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Ponto uniforme no cubo [0,1]^d (probabilidade geométrica).
# A: cair na bola inscrita (centro 1/2, raio 1/2).
# B: cair a menos de 0,05 da fronteira do cubo (casca).
# Distância entre dois pontos independentes, dividida por sqrt(d/6).
g = Gerador(2027)
n = 10000
dims = [2, 3, 5, 10, 20, 50, 100]
print(f"n = {n} pontos por dimensão")
print("  d  P(A) exata  P(A) sim.  P(B) exata  P(B) sim.")
dist = {}
for d in dims:
    x = g.unif(n * d).reshape(n, d)
    pa = math.pi ** (d / 2) / math.gamma(d / 2 + 1) / 2 ** d
    dentro = ((x - 0.5) ** 2).sum(axis=1) <= 0.25
    pb = 1 - 0.9 ** d
    casca = np.minimum(x, 1 - x).min(axis=1) < 0.05
    print(f"{d:3d}  {pa:10.3e}  {dentro.mean():9.4f}"
          f"  {pb:10.4f}  {casca.mean():9.4f}")
    par = x[0::2] - x[1::2]
    r = np.sqrt((par ** 2).sum(axis=1)) / math.sqrt(d / 6)
    dist[d] = (r.mean(), r.std(ddof=1) / r.mean())
print("Distância entre pares / sqrt(d/6): média e CV")
for d in dims:
    m, cv = dist[d]
    print(f"{d:3d}  média = {m:.4f}  CV = {cv:.4f}")
