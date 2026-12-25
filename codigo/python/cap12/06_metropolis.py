"""Cap. 12: Metropolis numa posteriori bimodal (modelo de Cauchy)."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import math  # noqa: E402
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

x = [-2.3, -1.6, 2.9, 3.4, 4.0]  # medições (sensor ruidoso)


def lpost(t):  # log-posteriori (sem const.)
    s = -t ** 2 / 50                         # priori N(0, 5^2)
    for xi in x:
        s = s - math.log1p((xi - t) ** 2)    # verossimilhança Cauchy
    return s


# "verdade" numérica numa grade fina
h = 0.001
grade = -10 + h * np.arange(20001)
dens = np.exp([lpost(t) for t in grade])
dens = dens / np.sum(dens * h)
media_ex = np.sum(grade * dens * h)
ppos_ex = np.sum(dens[grade > 0] * h)
print(f"Grade: E(theta | x) = {media_ex:.3f} ; "
      f"P(theta > 0 | x) = {ppos_ex:.3f}")
g = Gerador(2027)
n, queima = 20000, 1000
print(f"\n{'passo':>6} {'aceita':>10} {'média':>10} "
      f"{'P(theta > 0)':>14}")
for s in (0.2, 2, 20):
    z = g.normal(n)
    u = g.unif(n)
    th = np.zeros(n)
    atual = -2.0
    lp = lpost(atual)
    ac = 0
    for t in range(n):
        prop = atual + s * z[t]
        lprop = lpost(prop)
        if math.log(u[t]) < lprop - lp:
            atual, lp = prop, lprop
            ac += 1
        th[t] = atual
    th = th[queima:]
    print(f"{s:6.1f} {ac / n:10.3f} {th.mean():10.3f} "
          f"{np.mean(th > 0):14.3f}")
