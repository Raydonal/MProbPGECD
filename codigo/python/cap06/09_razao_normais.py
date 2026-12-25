"""Cap. 6: A razão de duas normais é Cauchy."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
n = 100000
z = g.normal(2 * n).reshape(n, 2)
r = z[:, 0] / z[:, 1]
print(f"R = Z1/Z2 com {n} pares de N(0,1) independentes")
print(f"  P(|R| <= 1): simulada {np.mean(np.abs(r) <= 1):.4f}, "
      f"exata 0.5000")
ex = 0.5 + np.arctan(2) / np.pi
print(f"  P(R <= 2):   simulada {np.mean(r <= 2):.4f}, "
      f"exata {ex:.4f}")
print(f"  mediana amostral = {np.median(r):.4f}")
print("  médias acumuladas: R (Cauchy) e Z1 (normal)")
for m in (100, 1000, 10000, 100000):
    print(f"    n = {m:6d}:  {r[:m].mean():9.4f}   "
          f"{z[:m, 0].mean():8.4f}")
print(f"  maior |R| observado = {np.abs(r).max():.1f}")
