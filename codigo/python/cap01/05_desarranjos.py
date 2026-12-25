"""Cap. 1: Desarranjos e o sorteio do amigo secreto."""
import sys
from math import e, factorial
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

D = [1, 0]                          # D_0, D_1
for n in range(2, 21):
    D.append((n - 1) * (D[n - 1] + D[n - 2]))
print(" n         D_n   P(algum tira a si mesmo)")
for n in [2, 3, 4, 5, 6, 8, 10]:
    print(f"{n:2d} {D[n]:11d} {1 - D[n] / factorial(n):14.6f}")
print(f"n = 20: P = {1 - D[20] / factorial(20):.6f}")
print(f"Limite 1 - 1/e = {1 - 1 / e:.6f}")

# Simulação do amigo secreto com n = 20 (Fisher-Yates)
g = Gerador(2027)
n, R = 20, 50000
refazer = 0
pontos_fixos = np.zeros(R)
for r in range(R):
    p = list(range(n))
    u = g.unif(n - 1)
    for t, i in enumerate(range(n - 1, 0, -1)):
        j = int(u[t] * (i + 1))
        p[i], p[j] = p[j], p[i]
    f = sum(p[i] == i for i in range(n))
    pontos_fixos[r] = f
    refazer += f > 0
print(f"\nSimulação: {R} sorteios com n = {n}")
print(f"Proporção com alguém tirando a si mesmo: {refazer / R:.4f}")
print(f"Média de pessoas que tiram a si mesmas:  "
      f"{pontos_fixos.mean():.4f}")
