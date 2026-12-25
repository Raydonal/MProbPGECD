"""Cap. 12: Princípio da reflexão e o problema da votação."""
# Enumeramos TODAS as 2^10 trajetórias de 10 passos e conferimos
# as fórmulas obtidas pelo princípio da reflexão.
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from itertools import combinations  # noqa: E402
from math import comb  # noqa: E402
import numpy as np  # noqa: E402

n = 10
m = np.arange(2 ** n)
bits = (m[:, None] >> np.arange(n)) & 1
S = np.cumsum(2 * bits - 1, axis=1)          # S_1, ..., S_10
print("Trajetórias de", n, "passos:", S.shape[0])
u10 = comb(n, n // 2) / 2 ** n
print(f"P(S_10 = 0)                 = {u10:.4f}")
nunca = np.mean(np.all(S != 0, axis=1))
print(f"P(S_1,...,S_10 todos != 0)  = {nunca:.4f}")
positivo = np.mean(np.all(S > 0, axis=1))
print(f"P(S_1,...,S_10 todos > 0)   = {positivo:.4f}")
# Máximo: P(M_10 >= 3) = 2 P(S_10 >= 4) (S_10 é par)
M = S.max(axis=1)
print(f"P(M_10 >= 3) enumerado      = {np.mean(M >= 3):.4f}")
r = 2 * np.mean(S[:, -1] >= 4)
print(f"2 P(S_10 >= 4) (reflexão)   = {r:.4f}")
# Votação: alfa = 6 votos para A, beta = 4 para B
alfa, beta = 6, 4
tot = alfa + beta
lider = []
for pos in combinations(range(tot), alfa):   # posições dos votos de A
    x = -np.ones(tot)
    x[list(pos)] = 1
    lider.append(np.all(np.cumsum(x) > 0))
lider = np.array(lider)
print("\nVotação com", alfa, "x", beta, "votos")
print("Ordens de apuração:", len(lider), "; A sempre na frente:",
      lider.sum())
print(f"Proporção = {lider.mean():.4f} ; fórmula (a-b)/(a+b) = "
      f"{(alfa - beta) / tot:.4f}")
