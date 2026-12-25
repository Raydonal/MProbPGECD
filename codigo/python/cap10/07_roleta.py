"""Cap. 10: A vantagem da casa na roleta europeia."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

from scipy.stats import binom  # noqa: E402

p = 18 / 37                    # P(vermelho)
mu = 1 / 37                    # lucro esperado da casa por aposta
print(f"lucro esperado da casa por ficha: 1/37 = {mu:.5f}")
g = Gerador(2027)
N = 1000000
verm = g.unif(N) < p
lucro = np.where(verm, -1, 1)  # do ponto de vista da casa
S = np.cumsum(lucro)
print("\n      n   lucro S_n   S_n/n   S_n - n/37")
for k in [100, 1000, 10000, 100000, 1000000]:
    s = int(S[k - 1])
    print(f"{k:7d} {s:11d} {s / k:7.4f} {s - k * mu:+12.1f}")

print("\nP(casa perde após n fichas) = P(Bin(n, 18/37) > n/2)")
for k in [100, 1000, 10000, 100000, 1000000]:
    print(f"n = {k:7d}: {binom.sf(k // 2, k, p):.3e}")

# Falácia do apostador: depois de 5 não-vermelhos seguidos
seq = 0
cont = verm_dep = 0
for v in verm:
    if seq >= 5:
        cont += 1
        verm_dep += int(v)
    seq = 0 if v else seq + 1
print(f"\nApós >= 5 não-vermelhos seguidos: {cont} giros,")
print(f"freq. de vermelho no giro seguinte = {verm_dep / cont:.4f}"
      f" (18/37 = {p:.4f})")
