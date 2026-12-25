"""Cap. 11: Soma de ruídos uniformes: TCL, valor exato e simulação."""
import sys
from math import comb, factorial, floor
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import norm  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

n, a, c = 20, 10.0, 105.0
mu, var = n * a / 2, n * a ** 2 / 12
z = (c - mu) / np.sqrt(var)
print(f"V = soma de {n} U(0,{a:g}); E(V) = {mu:g},"
      f" Var(V) = {var:.3f}")
print(f"z = {z:.4f}   TCL: P(V > {c:g}) = {norm.sf(z):.4f}")
# Irwin-Hall: P(soma de n U(0,1) <= x)
x = c / a
F = sum((-1) ** k * comb(n, k) * (x - k) ** n
        for k in range(floor(x) + 1)) / factorial(n)
print(f"Exato (Irwin-Hall): P(V > {c:g}) = {1 - F:.4f}")
g = Gerador(2027)
R = 20000
V = a * g.unif(R * n).reshape(R, n).sum(axis=1)
print(f"Simulacao ({R} rep.): P(V > {c:g}) = {np.mean(V > c):.4f}")
for c2 in (110.0, 120.0, 130.0, 150.0):
    x2 = c2 / a
    F2 = sum((-1) ** k * comb(n, k) * (x2 - k) ** n
             for k in range(floor(x2) + 1)) / factorial(n)
    z2 = (c2 - mu) / np.sqrt(var)
    print(f"P(V > {c2:g}): exato {1 - F2:.2e}  TCL {norm.sf(z2):.2e}")
