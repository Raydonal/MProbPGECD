"""Cap. 11: Overbooking: a chance de faltar assento."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import binom, norm  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

v, lug, p = 200, 190, 0.92
mu, dp = v * p, np.sqrt(v * p * (1 - p))
print(f"Vendidas {v}, assentos {lug}, comparecimento p = {p}")
print(f"E(S) = {mu:.1f}   DP(S) = {dp:.3f}")
exato = binom.sf(lug, v, p)
sem = norm.sf((lug - mu) / dp)
com = norm.sf((lug + 0.5 - mu) / dp)
print(f"P(S > {lug}) exata (binomial)      = {exato:.4f}")
print(f"TCL sem correcao de continuidade   = {sem:.4f}")
print(f"TCL com correcao de continuidade   = {com:.4f}")

g = Gerador(2027)
R = 5000
u = g.unif(R * v).reshape(R, v)
S = (u < p).sum(axis=1)
print(f"Simulacao ({R} voos): {np.mean(S > lug):.4f}")

print("\nVendas  P(faltar) exata  TCL c/ correcao")
for m in range(195, 211, 3):
    mm, dd = m * p, np.sqrt(m * p * (1 - p))
    print(f"{m:5d}   {binom.sf(lug, m, p):10.4f}"
          f"   {norm.sf((lug + 0.5 - mm) / dd):10.4f}")
m = lug
while binom.sf(lug, m + 1, p) <= 0.05:
    m += 1
print(f"\nMaximo de vendas com P(faltar) <= 5%: {m}")
print(f"  P(faltar) com {m} vendas = {binom.sf(lug, m, p):.4f}")
