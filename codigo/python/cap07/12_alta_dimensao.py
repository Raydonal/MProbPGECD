"""Cap. 7: Concentração em alta dimensão."""
import sys
from math import exp, log10, sqrt
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Z em R^d com coordenadas N(0,1) iid: |Z|/sqrt(d) e o cosseno
# entre dois vetores independentes; R pares por dimensão
g = Gerador(2027)
R = 50
print("   d  média |Z|/√d  DP |Z|/√d  máx |cos|  1/√d")
for d in [10, 100, 1000, 10000]:
    z = np.array(g.normal(2 * R * d)).reshape(2 * R, d)
    nz = np.sqrt((z ** 2).sum(axis=1))
    cs = (z[0::2] * z[1::2]).sum(axis=1) / (nz[0::2] * nz[1::2])
    r = nz / sqrt(d)
    print(f"{d:5d} {r.mean():12.4f} {r.std(ddof=1):10.4f}"
          f" {np.abs(cs).max():10.4f} {1 / sqrt(d):6.4f}")

# Chebyshev para |Z|^2/d: Var = 2/d
print("\nChebyshev: P(||Z|^2/d - 1| >= 0,1) <= 200/d")
# Hoeffding para vetores de sinais em {-1, 1}^d:
# P(|cos| >= eps) <= 2 exp(-d eps^2 / 2); cota da união nos pares
d, eps, N = 10000, 0.1, 10 ** 6
pares = N * (N - 1) / 2
cota = pares * 2 * exp(-d * eps ** 2 / 2)
print(f"N = 10^6 vetores de sinais em d = {d}, eps = {eps}:")
print(f"P(algum par com |cos| >= eps) <= 10^{log10(cota):.1f}")
