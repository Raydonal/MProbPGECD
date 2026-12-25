"""Cap. 6: Dados sintéticos com cópula gaussiana e o que se perde."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.integrate import quad  # noqa: E402
from scipy.stats import norm, rankdata, kendalltau  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
n = 4000
th = 2.0                           # Clayton com tau = 0,5
u = g.unif(n)
w = g.unif(n)
v = (u ** (-th) * (w ** (-th / (1 + th)) - 1) + 1) ** (-1 / th)
x1 = -np.log(1 - u)                # "dados reais": marginais Exp(1)
x2 = np.exp(norm.ppf(v))           # e lognormal
print(f"Dados: n = {n}, cópula de Clayton (theta = 2)")
# sintetizador: escores normais -> rho -> normal -> quantis empíricos
e1 = norm.ppf(rankdata(x1) / (n + 1))
e2 = norm.ppf(rankdata(x2) / (n + 1))
r = np.corrcoef(e1, e2)[0, 1]
print(f"  rho estimado nos escores normais = {r:.4f}")
z1 = g.normal(n)
z2 = r * z1 + np.sqrt(1 - r ** 2) * g.normal(n)
i1 = np.ceil(n * norm.cdf(z1)).astype(int) - 1
i2 = np.ceil(n * norm.cdf(z2)).astype(int) - 1
s1 = np.sort(x1)[i1]
s2 = np.sort(x2)[i2]
print("\n                      original   sintético")
print(f"  tau de Kendall        {kendalltau(x1, x2)[0]:.4f}     "
      f"{kendalltau(s1, s2)[0]:.4f}")
print(f"  mediana de X1         {np.median(x1):.4f}     "
      f"{np.median(s1):.4f}")
q1 = np.sort(x1)[int(np.ceil(0.05 * n)) - 1]
q2 = np.sort(x2)[int(np.ceil(0.05 * n)) - 1]
p_o = np.mean((x1 < q1) & (x2 < q2))
p_s = np.mean((s1 < q1) & (s2 < q2))
print(f"  P(ambas < quantil 5%) {p_o:.4f}     {p_s:.4f}")


def cg(u, rho):
    a = norm.ppf(u)
    c = np.sqrt(1 - rho ** 2)
    f = lambda x: norm.pdf(x) * norm.cdf((a - rho * x) / c)  # noqa
    return quad(f, -np.inf, a, epsabs=1e-13)[0]


c_cl = (2 * 0.05 ** (-th) - 1) ** (-1 / th)
c_ga = cg(0.05, np.sin(np.pi / 4))
print(f"  C(0,05; 0,05) exata: Clayton {c_cl:.4f}, "
      f"gaussiana {c_ga:.4f}")
