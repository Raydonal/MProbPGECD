"""Cap. 6: Estatísticas de ordem de uniformes e exponenciais."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import beta  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
n, R = 5, 50000
u = np.sort(g.unif(n * R).reshape(R, n), axis=1)
print(f"Uniformes: n = {n}, {R} réplicas")
print("  k   média simulada   k/(n+1)")
for k in range(1, n + 1):
    print(f"  {k}      {u[:, k - 1].mean():.4f}        "
          f"{k / (n + 1):.4f}")
p = np.mean(u[:, 2] <= 0.3)
print(f"  P(U_(3) <= 0,3): simulada {p:.4f}, "
      f"Beta(3,3) {beta.cdf(0.3, 3, 3):.4f}")
amp = u[:, n - 1] - u[:, 0]
ex = 1 - (n * 0.5 ** (n - 1) - (n - 1) * 0.5 ** n)
print(f"  P(amplitude > 0,5): simulada {np.mean(amp > 0.5):.4f}, "
      f"exata {ex:.4f}")

# Exponenciais: mínimo, máximo e espaçamentos (Rényi)
e = np.sort(-np.log(g.unif(n * R)).reshape(R, n), axis=1)
h5 = sum(1 / j for j in range(1, n + 1))
print(f"\nExponenciais Exp(1): n = {n}")
print(f"  E[min]: simulada {e[:, 0].mean():.4f}, exata {1 / n:.4f}")
print(f"  E[max]: simulada {e[:, -1].mean():.4f}, exata {h5:.4f}")
esp = np.diff(np.column_stack([np.zeros(R), e]), axis=1)
print("  espaçamentos D_k = E_(k) - E_(k-1): média e 1/(n-k+1)")
for k in range(1, n + 1):
    print(f"    k = {k}: {esp[:, k - 1].mean():.4f}   "
          f"{1 / (n - k + 1):.4f}")
