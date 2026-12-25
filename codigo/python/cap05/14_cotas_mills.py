"""Cap. 5: A cauda da normal: cotas de Mills e de Chernoff."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import norm  # noqa: E402

print("   x    P(Z > x)   inferior   superior   Chernoff")
for x in [0.5, 1, 2, 3, 4, 5, 6]:
    phi = norm.pdf(x)
    print(f"{x:4.1f} {norm.sf(x):10.3e} {x / (1 + x**2) * phi:10.3e}"
          f" {phi / x:10.3e} {np.exp(-x**2 / 2):10.3e}")

print("\nmaximo de n normais padrao independentes")
print("        n  mediana do max  sqrt(2 log n)   razao")
for n in [10, 100, 10**4, 10**6, 10**8]:
    med = norm.isf(1 - 0.5**(1 / n))     # P(max <= med) = 1/2
    s = np.sqrt(2 * np.log(n))
    print(f"{n:9d} {med:15.4f} {s:14.4f} {med / s:7.4f}")
