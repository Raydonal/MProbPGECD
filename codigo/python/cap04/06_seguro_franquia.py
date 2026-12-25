"""Cap. 4: Seguro com franquia e limite: uma variável mista."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import math  # noqa: E402
import numpy as np  # noqa: E402
from scipy.stats import norm  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

mu, s = 8.0, 1.0                    # log X ~ N(mu, s^2), X em R$
d, L = 1000.0, 15000.0              # franquia e indenização máxima


def lev(u):                         # E[min(X, u)] da lognormal
    z = (math.log(u) - mu) / s
    return (math.exp(mu + s**2 / 2) * norm.cdf(z - s)
            + u * (1 - norm.cdf(z)))


p0 = norm.cdf((math.log(d) - mu) / s)
pL = 1 - norm.cdf((math.log(d + L) - mu) / s)
ey = lev(d + L) - lev(d)
n = 20000
g = Gerador(2027)
x = np.exp(mu + s * g.normal(n))
y = np.minimum(np.maximum(x - d, 0), L)
print("                     simulado    teórico")
print(f"P(Y = 0)            {np.mean(y == 0):9.4f}  {p0:9.4f}")
print(f"P(Y = L)            {np.mean(y == L):9.4f}  {pL:9.4f}")
print(f"P(0 < Y < L)        {np.mean((y > 0) & (y < L)):9.4f}"
      f"  {1 - p0 - pL:9.4f}")
print(f"E[X] (sem contrato) {x.mean():9.2f}"
      f"  {math.exp(mu + s**2/2):9.2f}")
print(f"E[Y] (indenização)  {y.mean():9.2f}  {ey:9.2f}")
