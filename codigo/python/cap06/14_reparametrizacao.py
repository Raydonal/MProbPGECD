"""Cap. 6: Gradiente de uma esperança: reparametrização e escore."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# L(mu, sigma) = E f(Z), Z ~ N(mu, sigma^2), f(z) = z^2
# dL/dmu = 2 mu. Estimadores de uma amostra:
#   reparametrização: f'(mu + sigma e) = 2 (mu + sigma e)
#   escore: f(Z) (Z - mu) / sigma^2
mu, sigma, N = 1.0, 1.0, 100000
g = Gerador(2027)
e = g.normal(N)
z = mu + sigma * e
rep = 2 * z
esc = z ** 2 * (z - mu) / sigma ** 2
print(f"mu = {mu:g}, sigma = {sigma:g}, dL/dmu = {2 * mu:g};"
      f" {N} sorteios")
print("                 média   variância  (teoria: média, var)")
print(f"reparametrização {rep.mean():6.3f} {rep.var(ddof=1):9.3f}"
      "   (2, 4)")
print(f"escore           {esc.mean():6.3f} {esc.var(ddof=1):9.3f}"
      "   (2, 30)")
print("Sorteios para erro-padrão 0,01 (variância teórica / 0,0001):")
print(f"  reparametrização: {round(4 / 1e-4)}; escore:"
      f" {round(30 / 1e-4)}")
