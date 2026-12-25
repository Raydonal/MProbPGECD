"""Cap. 9: Incerteza epistêmica e aleatória pela variância total."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Regressão bayesiana pela origem: y = theta x + e, e ~ N(0, 1),
# priori theta ~ N(0, 10^2), theta verdadeiro = 1,5.
# Previsão de um novo Y em x* = 2.
g = Gerador(2027)
x = 3 * g.unif(1000)
y = 1.5 * x + g.normal(1000)
xs = 2.0
print("     n  E[theta|y]  epist.  aleat.   total  % epist."
      "  total MC")
for n in [5, 20, 100, 1000]:
    prec = 1 / 100 + np.sum(x[:n]**2)
    m = np.sum(x[:n] * y[:n]) / prec
    s2 = 1 / prec
    ep, al = xs**2 * s2, 1.0
    th = m + np.sqrt(s2) * g.normal(20000)
    ynovo = th * xs + g.normal(20000)
    vmc = np.mean((ynovo - ynovo.mean())**2)
    print(f"{n:6d} {m:11.4f} {ep:7.4f} {al:7.4f} {ep + al:7.4f}"
          f" {100 * ep / (ep + al):8.1f} {vmc:9.4f}")
