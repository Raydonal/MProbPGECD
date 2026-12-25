"""Cap. 5: Lei de Zipf nos símbolos de um texto."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

V, s = 50000, 1.0
r = np.arange(1, V + 1)
w = r ** (-s)
H = w.sum()
p = w / H
F = np.cumsum(p)
F[-1] = 1.0
print(f"1. Zipf com V = {V} tipos e expoente s = {s:.1f}")
print(f"H_V = {H:.4f}; cotas ln(V+1) = {np.log(V + 1):.4f},"
      f" 1 + ln V = {1 + np.log(V):.4f}")
for m in [10, 100, 1000, 10000]:
    print(f"massa dos {m:5d} tipos mais frequentes = {F[m - 1]:.4f}")

print("\n2. Massa não vista esperada após M símbolos")
for M in [10 ** 4, 10 ** 5, 10 ** 6]:
    print(f"M = {M:7d}: {np.sum(p * (1 - p) ** M):.4f}")

print("\n3. Corpus simulado (inversão), M = 100000")
M = 100000
g = Gerador(2027)
x = np.searchsorted(F, g.unif(M), side="left") + 1
cont = np.bincount(x, minlength=V + 1)[1:]
vistos = cont > 0
S1 = int(np.sum(cont == 1))
print(f"tipos distintos = {int(vistos.sum())}, vistos uma vez = {S1}")
print(f"massa não vista (exata) = {p[~vistos].sum():.4f}")
print(f"estimativa de Good-Turing S1/M = {S1 / M:.4f}")
pos = np.sort(cont[vistos])[::-1]
k = np.arange(1, 101)
b = np.polyfit(np.log(k), np.log(pos[:100]), 1)[0]
print(f"inclinação log-log (100 primeiros postos) = {b:.4f}")
