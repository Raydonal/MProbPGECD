"""Cap. 10: Pesquisa eleitoral: a LGN e a margem de erro."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

from scipy.stats import binom  # noqa: E402

p, n, R = 0.52, 1000, 1000
g = Gerador(2027)
est = np.array([np.mean(g.unif(n) < p) for _ in range(R)])
me = 1.96 * np.sqrt(0.25 / n)
print(f"p = {p}, n = {n}, {R} pesquisas simuladas")
print(f"média das estimativas = {est.mean():.4f}")
print(f"dp das estimativas = {est.std(ddof=1):.4f} "
      f"(teórico {np.sqrt(p * (1 - p) / n):.4f})")
print(f"margem de erro 1,96 sqrt(1/(4n)) = {me:.4f}")
print(f"fração com |p_hat - p| <= margem: "
      f"{np.mean(np.abs(est - p) <= me):.3f}")
print(f"fração com candidato 'atrás' (p_hat < 0,5): "
      f"{np.mean(est < 0.5):.3f}")
print(f"exato P(p_hat < 0,5) = {binom.cdf(499, n, p):.4f}")
for m in [0.03, 0.02, 0.01]:
    print(f"n para margem {m:.2f}: "
          f"{int(np.ceil((1.96 / (2 * m))**2))}")
