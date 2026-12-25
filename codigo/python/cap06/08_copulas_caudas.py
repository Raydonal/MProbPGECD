"""Cap. 6: Cópulas, quedas conjuntas e risco de carteira."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.integrate import quad  # noqa: E402
from scipy.stats import norm  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

tau = 0.5                         # mesmo tau de Kendall nas três
rho = np.sin(np.pi * tau / 2)     # gaussiana
thc = 2 * tau / (1 - tau)         # Clayton
thg = 1 / (1 - tau)               # Gumbel
print(f"tau = {tau}: rho = {rho:.4f}, theta_C = {thc:.1f}, "
      f"theta_G = {thg:.1f}")


def c_gauss(u):
    a = norm.ppf(u)
    f = lambda x: norm.pdf(x) * norm.cdf((a - rho * x)
                                         / np.sqrt(1 - rho ** 2))
    return quad(f, -np.inf, a, epsabs=1e-13)[0]


def c_clayton(u):
    return (2 * u ** (-thc) - 1) ** (-1 / thc)


def c_gumbel(u):
    return u ** (2 ** (1 / thg))


u0 = 0.01
print(f"\nP(as duas quedas abaixo do quantil {u0}) = C(u, u)")
for nome, c in [("independência", lambda u: u * u), ("gaussiana",
                                                     c_gauss),
                ("Clayton", c_clayton), ("Gumbel", c_gumbel)]:
    v = c(u0)
    print(f"  {nome:14s} C = {v:.6f}   "
          f"P(2a cai | 1a cai) = {v / u0:.3f}")
print(f"  lambda_L: Clayton {2 ** (-1 / thc):.4f}, gaussiana 0, "
      f"Gumbel 0")
print(f"  lambda_U: Gumbel {2 - 2 ** (1 / thg):.4f}")

# Simulação: retornos com marginais N(0,1) e as três cópulas
g = Gerador(2027)
n = 100000
z = g.normal(2 * n).reshape(n, 2)
ga = np.column_stack([z[:, 0], rho * z[:, 0]
                      + np.sqrt(1 - rho ** 2) * z[:, 1]])
w = g.unif(2 * n).reshape(n, 2)
vc = (w[:, 0] ** (-thc) * (w[:, 1] ** (-thc / (1 + thc)) - 1)
      + 1) ** (-1 / thc)
cl = norm.ppf(np.column_stack([w[:, 0], vc]))
a = 1 / thg
k = g.unif(4 * n).reshape(n, 4)
th, e0 = np.pi * k[:, 0], -np.log(k[:, 1])
s = (np.sin(a * th) / np.sin(th) ** (1 / a)
     * (np.sin((1 - a) * th) / e0) ** ((1 - a) / a))
ug = np.exp(-(-np.log(k[:, 2:4]) / s[:, None]) ** a)
gu = norm.ppf(ug)
q = norm.ppf(u0)
print(f"\nSimulação, {n} dias por cópula (retornos N(0,1))")
print("  cópula       P(ambos < q01)  VaR99   ES99")
for nome, r in [("gaussiana", ga), ("Clayton", cl), ("Gumbel", gu)]:
    pj = np.mean((r[:, 0] < q) & (r[:, 1] < q))
    perda = -(r[:, 0] + r[:, 1]) / 2
    var = np.quantile(perda, 0.99)
    es = perda[perda >= var].mean()
    print(f"  {nome:10s}   {pj:.5f}        {var:.3f}   {es:.3f}")
print(f"  VaR99 exato (gaussiana) = "
      f"{norm.ppf(0.99) * np.sqrt((1 + rho) / 2):.3f}")
