"""Cap. 11: Número de recordes: um TCL de Lindeberg-Feller."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import norm  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

n, R = 1000, 1000
k = np.arange(1, n + 1)
m, v = np.sum(1 / k), np.sum(1 / k - 1 / k ** 2)
print(f"n = {n}: E(R_n) = H_n = {m:.3f}, log n = {np.log(n):.3f}")
print(f"Var(R_n) = {v:.3f}")
g = Gerador(2027)
u = g.unif(R * n).reshape(R, n)
rec = (u == np.maximum.accumulate(u, axis=1)).sum(axis=1)
print(f"Simulacao ({R} sequencias): media {rec.mean():.3f},"
      f" variancia {rec.var(ddof=1):.3f}")
z = (rec - m) / np.sqrt(v)
print("P(Z <= z): simulada vs normal")
for c in (-1.0, 0.0, 1.0, 2.0):
    print(f"  z = {c:4.1f}: {np.mean(z <= c):.3f}  {norm.cdf(c):.3f}")
print(f"P(R_n >= 12) simulada {np.mean(rec >= 12):.3f},"
      f" normal c/ correcao {norm.sf((11.5 - m) / np.sqrt(v)):.3f}")
