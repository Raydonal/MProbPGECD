"""Cap. 7: Quantas figurinhas para completar o álbum da Copa?"""
import sys
from math import log, sqrt
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

n, pacote = 980, 7
H = sum(1 / k for k in range(1, n + 1))
H2 = sum(1 / k ** 2 for k in range(1, n + 1))
et = n * H
dp = sqrt(n ** 2 * H2 - n * H)
print(f"Álbum com n = {n} figurinhas")
print(f"E(T) = n H_n = {et:.1f} figurinhas "
      f"(~ {et / pacote:.0f} pacotes de {pacote})")
print(f"DP(T) = {dp:.1f};  n log n + 0,5772 n = "
      f"{n * log(n) + 0.5772 * n:.1f}")
for m in [10, 50, 100]:
    Hm = sum(1 / k for k in range(1, m + 1))
    print(f"m = {m:3d}: últimas m custam {n * Hm:7.1f}; "
          f"parar e pedir as m: {n * (H - Hm) + m:7.1f}")
# Chebyshev: P(T >= E T + c) <= Var/(Var + c^2) (Cantelli)
for c in [2, 3]:
    print(f"Cantelli: P(T >= E T + {c} DP) <= {1 / (1 + c ** 2):.3f}")

# Simulação: T = soma de geométricas (tempo para cada nova)
g = Gerador(2027)
R = 1000
T = np.zeros(R)
pk = (n - np.arange(n)) / n       # p_1 = 1, ..., p_n = 1/n
for r in range(R):
    u = g.unif(n - 1)
    espera = 1 + np.floor(np.log(u) / np.log(1 - pk[1:]))
    T[r] = 1 + espera.sum()
print(f"\nSimulação de {R} álbuns")
print(f"média {T.mean():.1f}, DP {T.std(ddof=1):.1f}")
q = np.quantile(T, [0.05, 0.5, 0.95])
print(f"quantis 5%, 50%, 95%: {q[0]:.0f}, {q[1]:.0f}, {q[2]:.0f}")
print(f"P(T > E T + 2 DP) simulada: {np.mean(T > et + 2 * dp):.3f}")
