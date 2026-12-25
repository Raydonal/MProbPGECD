"""Cap. 10: Monte Carlo: uma opção e uma integral em dimensão 10."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

from scipy.stats import norm  # noqa: E402

# (a) Opção de compra europeia (Black-Scholes)
S0, K, r, s, T = 100.0, 105.0, 0.05, 0.2, 1.0
d1 = (np.log(S0 / K) + (r + s**2 / 2) * T) / (s * np.sqrt(T))
d2 = d1 - s * np.sqrt(T)
bs = S0 * norm.cdf(d1) - K * np.exp(-r * T) * norm.cdf(d2)
g = Gerador(2027)
z = g.normal(100000)
ST = S0 * np.exp((r - s**2 / 2) * T + s * np.sqrt(T) * z)
pay = np.exp(-r * T) * np.maximum(ST - K, 0)
print(f"(a) Opção de compra: preço exato (Black-Scholes) = {bs:.4f}")
print("       n   estimativa    erro   erro-padrão")
for n in [100, 1000, 10000, 100000]:
    m, ep = pay[:n].mean(), pay[:n].std(ddof=1) / np.sqrt(n)
    print(f"{n:8d} {m:12.4f} {m - bs:+7.4f} {ep:13.4f}")

# (b) Integral em dimensão 10: f(x) = prod (pi/2) sen(pi x_j), I = 1
d = 10
U = g.unif(100000 * d).reshape(100000, d)
f = np.prod(np.pi / 2 * np.sin(np.pi * U), axis=1)
print(f"\n(b) Integral em [0,1]^{d}: valor exato 1")
print(f"variância de f(U): (pi^2/8)^10 - 1 = "
      f"{(np.pi**2 / 8)**d - 1:.3f}")
print("       n   estimativa    erro   erro-padrão")
for n in [100, 1000, 10000, 100000]:
    m, ep = f[:n].mean(), f[:n].std(ddof=1) / np.sqrt(n)
    print(f"{n:8d} {m:12.4f} {m - 1:+7.4f} {ep:13.4f}")
print("Regra do ponto médio com m pontos por eixo (m^10 pontos):")
for m in [2, 3, 4]:
    t = (np.arange(m) + 0.5) / m
    v = (np.mean(np.pi / 2 * np.sin(np.pi * t)))**d
    print(f"m = {m}: {m**d:8d} pontos, valor = {v:.4f}")

# (c) Evento raro: n para erro relativo de 10% (um desvio-padrão)
print("\n(c) Evento raro: n = (1 - p) / (p * 0,1^2)")
for p in [1e-1, 1e-2, 1e-3, 1e-4]:
    n = int(np.ceil((1 - p) / (p * 0.1**2)))
    print(f"p = {p:.0e}: n = {n:9d}")
