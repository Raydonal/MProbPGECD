"""Cap. 5: Binomial contra Poisson: a cota de Le Cam."""
import sys
from math import exp
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402


def fp_poisson(lam, kmax):
    f = np.empty(kmax + 1)
    f[0] = exp(-lam)
    for k in range(1, kmax + 1):
        f[k] = f[k - 1] * lam / k
    return f


def fp_binom(n, p, kmax):
    f = np.zeros(kmax + 1)
    f[0] = (1 - p)**n
    for k in range(min(n, kmax)):
        f[k + 1] = f[k] * (n - k) / (k + 1) * p / (1 - p)
    return f


lam, kmax = 4.5, 150
poi = fp_poisson(lam, kmax)
print("Bin(n, 4,5/n) contra Poi(4,5)")
print("     n   dTV exata   Le Cam l^2/n   Barbour-Hall")
fbh = (1 - exp(-lam)) / lam
for n in [10, 20, 50, 100, 1000, 10000]:
    d = 0.5 * np.abs(fp_binom(n, lam / n, kmax) - poi).sum()
    c = lam**2 / n
    print(f"{n:6d} {d:11.5f} {c:14.5f} {fbh * c:14.5f}")

# Le Cam com probabilidades diferentes (Poisson-binomial)
p = 0.005 + 0.045 * np.arange(100) / 99
f = np.zeros(101)
f[0] = 1.0
for pi in p:                      # convolução, um ensaio por vez
    f[1:] = f[1:] * (1 - pi) + f[:-1] * pi
    f[0] = f[0] * (1 - pi)
lam2 = p.sum()
poi2 = fp_poisson(lam2, 100)
d2 = 0.5 * np.abs(f - poi2).sum() + 0.5 * (1 - poi2.sum())
print(f"\n100 ensaios com p_i de 0,005 a 0,05: soma p_i = {lam2:.3f}")
print(f"dTV exata = {d2:.5f}   cota soma p_i^2 = {(p**2).sum():.5f}")
print(f"P(S = 0): exata {f[0]:.4f}  Poisson {poi2[0]:.4f}")
print(f"P(S >= 5): exata {1 - f[:5].sum():.4f}  "
      f"Poisson {1 - poi2[:5].sum():.4f}")
