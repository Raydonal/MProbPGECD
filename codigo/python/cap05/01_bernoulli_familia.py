"""Cap. 5: Uma sequência de Bernoulli e suas filhas."""
import sys
from math import comb
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
p = 0.3
s = (g.unif(60000) < p).astype(int)     # 60 mil ensaios Ber(0,3)

# Binomial: sucessos em blocos de n = 10 ensaios
n = 10
x = s.reshape(-1, n).sum(axis=1)
print(f"Binomial(10; 0,3): {len(x)} blocos de 10 ensaios")
print("  k  freq.rel.  fp exata")
for k in range(8):
    fp = comb(n, k) * p**k * (1 - p)**(n - k)
    print(f"{k:3d} {np.mean(x == k):9.4f} {fp:9.4f}")
print(f"media = {x.mean():.3f} (teoria 3)   "
      f"var = {x.var(ddof=1):.3f} (teoria 2,1)")

# Geométrica: ensaios até cada sucesso (contando o sucesso)
pos = np.flatnonzero(s) + 1
espera = np.diff(np.concatenate(([0], pos)))
print(f"\nGeometrica(0,3): {len(espera)} esperas")
print("  k  freq.rel.  fp exata")
for k in range(1, 7):
    print(f"{k:3d} {np.mean(espera == k):9.4f} "
          f"{(1 - p)**(k - 1) * p:9.4f}")
print(f"media = {espera.mean():.3f} (teoria 1/p = 3,333)")

# Binomial negativa: fracassos antes do 3o sucesso
r = 3
m = len(pos) // r
fim = pos[r - 1::r][:m]
ini = np.concatenate(([0], fim[:-1]))
y = fim - ini - r
print(f"\nBN(3; 0,3): {len(y)} realizações (fracassos antes do 3o)")
print(f"media = {y.mean():.3f} (teoria r(1-p)/p = 7)")
print(f"var   = {y.var(ddof=1):.3f} (teoria r(1-p)/p^2 = 23,333)")
