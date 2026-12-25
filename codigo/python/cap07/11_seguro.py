"""Cap. 7: Prêmio de seguro e utilidade esperada."""
import sys
from math import exp, log, sqrt
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Perda anual de um carro de R$ 60 mil
perdas = np.array([0.0, 5000.0, 60000.0])
probs = np.array([0.88, 0.10, 0.02])
el = np.sum(probs * perdas)
dl = sqrt(np.sum(probs * perdas ** 2) - el ** 2)
print(f"E(L) = {el:.0f};  DP(L) = {dl:.0f}")

# Segurado com utilidade log e riqueza w: prêmio máximo
for w in [80000, 150000, 1000000]:
    ce = exp(np.sum(probs * np.log(w - perdas)))
    print(f"w = {w:7d}: prêmio máximo = {w - ce:7.0f}")

# Seguradora com utilidade exponencial (aversão a)
for a in [1e-5, 5e-5]:
    pe = log(np.sum(probs * np.exp(a * perdas))) / a
    print(f"prêmio exponencial, a = {a:.0e}: {pe:.0f}")

# Carteira de N apólices com prêmio (1 + theta) E(L)
N, R, theta = 1000, 1000, 0.10
g = Gerador(2027)
ruina = 0
for r in range(R):
    u = g.unif(N)
    total = 5000.0 * np.sum((u >= 0.88) & (u < 0.98)) \
        + 60000.0 * np.sum(u >= 0.98)
    ruina += total > N * (1 + theta) * el
cheb = (N * dl ** 2) / ((N * dl ** 2) + (N * theta * el) ** 2)
print(f"\nN = {N} apólices, carregamento {theta:.0%}")
print(f"P(sinistros > prêmios): simulada {ruina / R:.3f}; "
      f"Cantelli <= {cheb:.3f}")

# Carregamento para P(ruína) ~ 1% pela aproximação normal
z = 2.326348
for N in [1000, 10000, 100000]:
    print(f"N = {N:6d}: carregamento ~ {z * dl / (sqrt(N) * el):.1%}")
