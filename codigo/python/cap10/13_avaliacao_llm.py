"""Cap. 10: Avaliar um modelo num banco de questões."""
import sys
from math import log, sqrt
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Dificuldade P de uma questão sorteada: 0,2 / 0,8 / 1,0
# com probabilidades 0,3 / 0,3 / 0,4; mu = E P = 0,7.
vals = np.array([0.2, 0.8, 1.0])
prob = np.array([0.3, 0.3, 0.4])
mu = np.sum(vals * prob)
vP = np.sum(vals ** 2 * prob) - mu ** 2
eP = mu - np.sum(vals ** 2 * prob)  # E[P(1 - P)]
print(f"mu = {mu:.2f}, Var P = {vP:.3f}, E[P(1-P)] = {eP:.3f}")
n = 500
print(f"n = {n} questões; dp teórico do escore:")
for m in (1, 5, 25):
    print(f"  m = {m:2d} respostas por questão:"
          f" {sqrt(vP / n + eP / (n * m)):.4f}")
print(f"  m = infinito:               {sqrt(vP / n):.4f}")
g = Gerador(2027)
R = 1000
for m in (1, 5):
    s = np.zeros(R)
    for r in range(R):
        idx = np.searchsorted(np.cumsum(prob), g.unif(n),
                              side="right")
        p = vals[idx]
        acertos = g.unif(n * m).reshape(n, m) < p[:, None]
        s[r] = acertos.mean()
    print(f"Simulação m = {m}: média {s.mean():.4f},"
          f" dp {s.std(ddof=1):.4f}")
print(f"Hoeffding (m = 1, delta = 0,05): raio"
      f" {sqrt(log(2 / 0.05) / (2 * n)):.4f}")
