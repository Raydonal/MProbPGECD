"""Cap. 6: O graveto quebrado em três pedaços."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
R = 100000
u = g.unif(2 * R).reshape(R, 2)
a = u.min(axis=1)
b = u.max(axis=1) - a
c = 1 - u.max(axis=1)
tri = (a < 0.5) & (b < 0.5) & (c < 0.5)
print(f"Graveto quebrado em 2 pontos uniformes ({R} réplicas)")
print(f"  P(triângulo) simulada = {tri.mean():.4f}")
print(f"  P(triângulo) exata    = {0.25:.4f}")

# Variante: quebra uma vez e depois quebra o pedaço MAIOR
v = g.unif(2 * R).reshape(R, 2)
x = v[:, 0]
maior = np.maximum(x, 1 - x)
menor = 1 - maior
p1 = v[:, 1] * maior
p2 = maior - p1
tri2 = (menor < 0.5) & (p1 < 0.5) & (p2 < 0.5)
print("\nVariante: quebrar o pedaço maior na 2a quebra")
print(f"  P(triângulo) simulada = {tri2.mean():.4f}")
print(f"  P(triângulo) exata    = {2 * np.log(2) - 1:.4f}")

# n pedaços formam um polígono se todos forem < 1/2
print("\nn pedaços formam um polígono (n - 1 quebras)")
for n in (3, 4, 5, 6):
    w = np.sort(g.unif((n - 1) * R).reshape(R, n - 1), axis=1)
    pts = np.column_stack([np.zeros(R), w, np.ones(R)])
    ped = np.diff(pts, axis=1)
    sim = np.mean(ped.max(axis=1) < 0.5)
    ex = 1 - n / 2 ** (n - 1)
    print(f"  n = {n}: simulada = {sim:.4f}   exata = {ex:.4f}")
