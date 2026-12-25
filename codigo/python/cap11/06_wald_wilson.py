"""Cap. 11: Cobertura exata dos intervalos de Wald e de Wilson."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import binom, norm  # noqa: E402

z = norm.ppf(0.975)


def limites(k, n):
    ph = k / n
    hw = z * np.sqrt(ph * (1 - ph) / n)
    c = (ph + z ** 2 / (2 * n)) / (1 + z ** 2 / n)
    hs = z / (1 + z ** 2 / n) * np.sqrt(ph * (1 - ph) / n
                                         + z ** 2 / (4 * n ** 2))
    return ph - hw, ph + hw, c - hs, c + hs


def cobertura(p, n):
    k = np.arange(n + 1)
    a, b, c, d = limites(k, n)
    w = binom.pmf(k, n, p)
    return (np.sum(w * ((a <= p) & (p <= b))),
            np.sum(w * ((c <= p) & (p <= d))))


print("Cobertura exata (nominal 0.95)")
print("  n     p     Wald    Wilson")
for n in (20, 50, 200):
    for p in (0.02, 0.10, 0.30, 0.50):
        cw, cs = cobertura(p, n)
        print(f"{n:3d}  {p:.2f}   {cw:.3f}   {cs:.3f}")
grade = np.linspace(0.01, 0.99, 981)
cv = np.array([cobertura(p, 50) for p in grade])
print("n = 50, p em [0,01; 0,99]:")
print(f"  cobertura media: Wald {cv[:, 0].mean():.3f}, "
      f"Wilson {cv[:, 1].mean():.3f}")
print(f"  cobertura minima: Wald {cv[:, 0].min():.3f}, "
      f"Wilson {cv[:, 1].min():.3f}")
k = 0
a, b, c, d = limites(k, 50)
print(f"k = 0 em n = 50: Wald [{a:.3f}; {b:.3f}]"
      f"  Wilson [{max(c, 0):.3f}; {d:.3f}]")
