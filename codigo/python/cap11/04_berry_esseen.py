"""Cap. 11: Distância de Kolmogorov exata e cota de Berry-Esseen."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import binom, gamma, norm  # noqa: E402

C = 0.4748


def dk_binom(n, p):
    k = np.arange(n + 1)
    z = (k - n * p) / np.sqrt(n * p * (1 - p))
    F = binom.cdf(k, n, p)
    Fm = F - binom.pmf(k, n, p)          # F(z-) no salto
    return max(np.max(np.abs(F - norm.cdf(z))),
               np.max(np.abs(Fm - norm.cdf(z))))


def dk_exp(n):
    z = np.linspace(-6, 6, 120001)
    x = n + np.sqrt(n) * z               # S_n ~ Gama(n, 1)
    return np.max(np.abs(gamma.cdf(x, n) - norm.cdf(z)))


print("Modelo      n      D_n exata   cota B-E   razao")
for p in (0.5, 0.1):
    rho = p * (1 - p) * (p ** 2 + (1 - p) ** 2)
    s3 = (p * (1 - p)) ** 1.5
    for n in (10, 100, 1000):
        d = dk_binom(n, p)
        b = C * rho / (s3 * np.sqrt(n))
        print(f"Ber({p:.1f})  {n:5d}   {d:9.4f}  {b:9.4f}"
              f"  {b / d:6.1f}")
rho = 12 / np.e - 2                       # E|X-1|^3, X ~ Exp(1)
for n in (10, 100, 1000):
    d = dk_exp(n)
    b = C * rho / np.sqrt(n)
    print(f"Exp(1)    {n:5d}   {d:9.4f}  {b:9.4f}  {b / d:6.1f}")
