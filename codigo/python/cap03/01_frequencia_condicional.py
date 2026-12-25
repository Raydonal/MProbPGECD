"""Cap. 3: Probabilidade condicional como frequência relativa."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# A = "pelo menos um 6"; B = "faces diferentes" (dois dados)
g = Gerador(2027)
R = 60000
d = np.floor(6 * g.unif(2 * R)).reshape(R, 2) + 1
A = (d == 6).any(axis=1)
B = d[:, 0] != d[:, 1]
nB, nA, nAB = B.sum(), A.sum(), (A & B).sum()
print(f"Lançamentos: {R}")
print(f"N(B) = {nB}, N(A) = {nA}, N(A e B) = {nAB}")
print(f"N(A e B)/N(B) = {nAB / nB:.4f}   (exato 1/3 = {1/3:.4f})")
print(f"N(A e B)/N(A) = {nAB / nA:.4f}   (exato 10/11 = {10/11:.4f})")
print(f"N(A)/R        = {nA / R:.4f}   (exato 11/36 = {11/36:.4f})")
for n in (100, 1000, 10000, 60000):
    bb, ab = B[:n].sum(), (A & B)[:n].sum()
    print(f"n = {n:6d}: frequência condicional = {ab / bb:.4f}")
