"""Cap. 11: Erro de Monte Carlo e intervalo de confiança."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.special import erf  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

I = np.sqrt(np.pi) / 2 * erf(1.0)   # integral de exp(-x^2) em [0,1]
print(f"Alvo: I = integral de exp(-x^2) em [0, 1] = {I:.6f}")
g = Gerador(2027)
for n in (100, 10000):
    h = np.exp(-g.unif(n) ** 2)
    est, ep = h.mean(), h.std(ddof=1) / np.sqrt(n)
    print(f"n = {n:5d}: estimativa {est:.5f}, EP {ep:.5f},"
          f" IC 95% [{est - 1.96 * ep:.5f}; {est + 1.96 * ep:.5f}]")
sig = np.sqrt(np.sqrt(np.pi / 8) * erf(np.sqrt(2)) - I ** 2)
print(f"DP exato de h(U): {sig:.5f}")
e = 0.001
nn = int(np.ceil((1.96 * sig / e) ** 2))
print(f"n para meia-largura {e}: {nn}")
R, n = 500, 1000
cobre = 0
for r in range(R):
    h = np.exp(-g.unif(n) ** 2)
    est, ep = h.mean(), h.std(ddof=1) / np.sqrt(n)
    cobre += abs(est - I) <= 1.96 * ep
print(f"Cobertura em {R} repeticoes (n = {n}): {cobre / R:.3f}")
