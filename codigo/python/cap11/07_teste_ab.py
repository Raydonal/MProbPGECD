"""Cap. 11: Teste A/B: tamanho de amostra e poder pelo TCL."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import norm  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

p1, p2, alfa, poder = 0.10, 0.11, 0.05, 0.80
za, zb = norm.ppf(1 - alfa / 2), norm.ppf(poder)
pb = (p1 + p2) / 2
d = p2 - p1
n = ((za * np.sqrt(2 * pb * (1 - pb))
      + zb * np.sqrt(p1 * (1 - p1) + p2 * (1 - p2))) / d) ** 2
n = int(np.ceil(n))
print(f"Conversao A = {p1:.2f}, B = {p2:.2f} (efeito {d:.3f})")
print(f"z(1-alfa/2) = {za:.3f}, z(poder) = {zb:.3f}")
print(f"n por grupo = {n}  (total {2 * n})")


def poder_n(m):
    se0 = np.sqrt(2 * pb * (1 - pb) / m)
    se1 = np.sqrt((p1 * (1 - p1) + p2 * (1 - p2)) / m)
    return (norm.sf((za * se0 - d) / se1)
            + norm.cdf((-za * se0 - d) / se1))


print("\nn por grupo    poder aproximado")
for m in (2000, 5000, 10000, n, 20000, 30000):
    print(f"{m:11d}    {poder_n(m):.3f}")
for dd in (0.005, 0.02):
    q2 = p1 + dd
    pbb = (p1 + q2) / 2
    nn = ((za * np.sqrt(2 * pbb * (1 - pbb))
           + zb * np.sqrt(p1 * (1 - p1) + q2 * (1 - q2))) / dd) ** 2
    print(f"efeito {dd:.3f}: n por grupo = {int(np.ceil(nn))}")

# Verificacao por simulacao: 400 testes A/B com n por grupo
g = Gerador(2027)
R, m = 400, n
rej = 0
for r in range(R):
    xa = np.sum(g.unif(m) < p1)
    xb = np.sum(g.unif(m) < p2)
    pp = (xa + xb) / (2 * m)
    zt = (xb - xa) / m / np.sqrt(2 * pp * (1 - pp) / m)
    rej += abs(zt) > za
print(f"\nSimulacao ({R} testes, n = {m}): poder = {rej / R:.3f}")
