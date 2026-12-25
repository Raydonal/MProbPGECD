"""Cap. 4: Valor em risco como quantil: normal versus caudas
pesadas."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import math  # noqa: E402
import numpy as np  # noqa: E402
from scipy.stats import norm, t as tdist  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# vol. diária 1%, carteira de R$ 1 mi
n, nu, sig, V = 50000, 4, 0.01, 1e6
g = Gerador(2027)
z = g.normal(n)
u = g.unif(2 * n).reshape(n, 2)
qui = -2 * np.log(u[:, 0]) - 2 * np.log(u[:, 1])   # qui-quadrado(4)
tt = z / np.sqrt(qui / nu)                         # t de Student(4)
rn = sig * z                                       # retorno normal
rt = sig * tt * math.sqrt((nu - 2) / nu)           # t com var. sig^2
k = int(0.01 * n)                                  # 1% piores dias


def var_es(r):
    perdas = np.sort(-r)[::-1]
    return perdas[k - 1], perdas[:k].mean()


print(f"Desvio-padrão amostral: normal {rn.std():.5f},"
      f" t {rt.std():.5f}")
qn = norm.ppf(0.99)
qt = tdist.ppf(0.99, nu) * math.sqrt((nu - 2) / nu)
print(f"Quantis teóricos 99% (em desvios-padrão): normal {qn:.3f},"
      f" t {qt:.3f}")
for nome, r in (("normal", rn), ("t(4)  ", rt)):
    v, e = var_es(r)
    print(f"{nome}: VaR99 = R$ {V * v:8.0f}   ES99 = R$ {V * e:8.0f}")
print(f"Pior dia: normal R$ {V * (-rn.min()):.0f},"
      f" t R$ {V * (-rt.min()):.0f}")
