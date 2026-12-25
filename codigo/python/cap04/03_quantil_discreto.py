"""Cap. 4: Inversão de uma distribuição discreta por busca em
tabela."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import math  # noqa: E402
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Número de chamadas por minuto numa central: Poisson(2.5)
lam, n = 2.5, 10000
g = Gerador(2027)
u = g.unif(n)
x = np.empty(n, dtype=int)
comp = 0
for i in range(n):
    k, p = 0, math.exp(-lam)
    F = p
    comp += 1
    while u[i] > F:                 # menor k com F(k) >= u
        k += 1
        p *= lam / k
        F += p
        comp += 1
    x[i] = k
print(" k  freq.rel  P(X=k)")
for k in range(9):
    pk = math.exp(-lam) * lam ** k / math.factorial(k)
    print(f"{k:2d}  {np.mean(x == k):.4f}   {pk:.4f}")
print(f"Média amostral = {x.mean():.4f} (teórica {lam})")
print(f"Comparações por amostra = {comp / n:.4f}"
      f" (teórico 1 + E[X] = {1 + lam})")
