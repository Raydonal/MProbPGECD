"""Cap. 5: Sinistros de seguro: lognormal contra Pareto."""
import sys
from math import erf, exp, log, sqrt
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def Phi(z):
    return 0.5 * (1 + erf(z / sqrt(2)))


# lognormal: mediana 5 (R$ mil)
mu, sig = log(5), 1.2
a = 1.5
xm = 5 / 2**(1 / a)                      # Pareto: mesma mediana
print(f"Pareto: x_m = {xm:.3f}, alfa = {a}")
print(f"medias teoricas: lognormal {exp(mu + sig**2 / 2):.2f}, "
      f"Pareto {a * xm / (a - 1):.2f}")
print("\nCaudas teoricas P(X > u)")
print("     u    lognormal       Pareto")
for u in [20, 100, 1000, 10000]:
    pl = 1 - Phi((log(u) - mu) / sig)
    pp = (xm / u)**a
    print(f"{u:6d} {pl:12.3e} {pp:12.3e}")

u = 100
d2 = (mu - log(u)) / sig
el = exp(mu + sig**2 / 2) * Phi(d2 + sig) - u * Phi(d2)
ep = xm**a * u**(1 - a) / (a - 1)
print(f"\nPremio puro do resseguro E[(X - 100)+]: lognormal {el:.3f}"
      f", Pareto {ep:.3f}")

g = Gerador(2027)
n = 10000
amostras = {"lognormal": np.exp(mu + sig * g.normal(n)),
            "Pareto": xm * g.unif(n)**(-1 / a)}
print(f"\n{n} sinistros simulados de cada modelo")
for nome, x in amostras.items():
    xs = np.sort(x)[::-1]
    top = xs[:n // 100].sum() / xs.sum()
    print(f"{nome:9s} mediana {np.median(x):5.2f}  "
          f"media {x.mean():6.2f}"
          f"  maximo {xs[0]:8.1f}")
    print(f"{'':9s} 1% maiores = {100 * top:4.1f}% do total; "
          f"maior = {100 * xs[0] / xs.sum():4.1f}%")
    me = [(x[x > v] - v).mean() for v in [10, 50, 100]]
    print(f"{'':9s} excesso medio e(u), u = 10, 50, 100: "
          f"{me[0]:.1f}, {me[1]:.1f}, {me[2]:.1f}")
