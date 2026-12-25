"""Cap. 7: A integral de Lebesgue por funções simples."""
import sys
from math import exp
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402

# X ~ Exp(1).  phi_n(X) = min(floor(2^n X)/2^n, n) é simples e
# cresce até X; calculamos E phi_n(X) de forma exata.
print("Aproximação de E X = 1 por funções simples, X ~ Exp(1)")
print(" n  valores   E phi_n(X)   1 - E phi_n(X)")
for n in range(1, 9):
    h = 2.0 ** (-n)
    k = np.arange(n * 2 ** n)
    massa = np.exp(-k * h) - np.exp(-(k + 1) * h)
    e_phi = np.sum(k * h * massa) + n * exp(-n)
    print(f"{n:2d} {n * 2 ** n + 1:8d} {e_phi:12.6f}"
          f" {1 - e_phi:14.6f}")

# Limite da parte "fatiada" (sem truncamento): h/(e^h - 1) -> 1
print("\nSó a discretização (sem truncar em n): h/(e^h - 1)")
for n in [1, 2, 4, 8, 16]:
    h = 2.0 ** (-n)
    print(f"n = {n:2d}: {h / (exp(h) - 1):.6f}")
