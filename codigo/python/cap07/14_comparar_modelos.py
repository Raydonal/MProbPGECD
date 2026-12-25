"""Cap. 7: Dois classificadores no mesmo conjunto de teste."""
import sys
from math import exp, sqrt
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Lei conjunta dos acertos (A, B): ambos, só A, só B, nenhum
pr = np.array([0.81, 0.04, 0.02, 0.13])
n, d = 2000, 0.04 - 0.02
s2 = (0.04 + 0.02) - d ** 2  # Var(D_i), D_i = A_i - B_i
print(f"Acurácias: A = {pr[0] + pr[1]:.2f}, B = {pr[0] + pr[2]:.2f},"
      f" d = {d:.2f}, n = {n}")
print(f"Var(D_i) = {s2:.4f}; dp(média pareada) = {sqrt(s2 / n):.5f}")
vi = (0.85 * 0.15 + 0.83 * 0.17) / n
print(f"dp com testes independentes de tamanho n = {sqrt(vi):.5f}")
print(f"Cotas para P(média de D <= 0), desvio eps = {d:.2f}:")
print(f"  Hoeffding (D em [-1, 1]): {exp(-n * d ** 2 / 2):.4f}")
print(f"  Chebyshev:               {s2 / (n * d ** 2):.4f}")
M = 1 + d
print(f"  Bernstein (M = {M:.2f}):     "
      f"{exp(-n * d ** 2 / (2 * (s2 + M * d / 3))):.4f}")
g = Gerador(2027)
R = 2000
dbar = np.zeros(R)
acum = np.cumsum(pr)
for r in range(R):
    c = np.searchsorted(acum, g.unif(n), side="right")
    dbar[r] = (np.sum(c == 1) - np.sum(c == 2)) / n
print(f"Simulação ({R} conjuntos de teste): média de D ="
      f" {dbar.mean():.4f},")
print(f"  dp = {dbar.std(ddof=1):.5f}, frequência de D <= 0:"
      f" {np.mean(dbar <= 0):.4f}")
