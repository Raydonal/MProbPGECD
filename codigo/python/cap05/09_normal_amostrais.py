"""Cap. 5: A normal como limite e as distribuições amostrais."""
import sys
from math import erf, sqrt
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def Phi(z):
    return 0.5 * (1 + erf(z / sqrt(2)))


# de Moivre-Laplace: X ~ Bin(100; 0,5), P(45 <= X <= 55)
n, p = 100, 0.5
f = np.zeros(n + 1)
f[0] = (1 - p)**n
for k in range(n):
    f[k + 1] = f[k] * (n - k) / (k + 1) * p / (1 - p)
mu, dp = n * p, sqrt(n * p * (1 - p))
print("X ~ Bin(100; 0,5): P(45 <= X <= 55)")
print(f"exata                     {f[45:56].sum():.4f}")
print(f"normal sem correcao       "
      f"{Phi((55 - mu) / dp) - Phi((45 - mu) / dp):.4f}")
print(f"normal com correcao (0,5) "
      f"{Phi((55.5 - mu) / dp) - Phi((44.5 - mu) / dp):.4f}")

# Gosset: amostras pequenas (n = 5) de uma normal
g = Gerador(2027)
B, m = 20000, 5
z = g.normal(B * m).reshape(B, m)
xb = z.mean(axis=1)
s2 = z.var(axis=1, ddof=1)
q = (m - 1) * s2                        # deve ser qui-quadrado(4)
t = xb / np.sqrt(s2 / m)                # deve ser t(4)
print(f"\n{B} amostras de tamanho 5 de N(0, 1)")
print(f"(n-1)S^2: media {q.mean():.3f} (teoria 4), "
      f"var {q.var(ddof=1):.3f} (teoria 8)")
print(f"P((n-1)S^2 > 9,488): {np.mean(q > 9.488):.4f} (teoria 0,05)")
print(f"P(|T| > 1,96):  {np.mean(np.abs(t) > 1.96):.4f} "
      f"(a normal diria 0,05)")
print(f"P(|T| > 2,776): {np.mean(np.abs(t) > 2.776):.4f} "
      f"(teoria t(4): 0,05)")
# razão de variâncias ~ F(4, 4)
r = s2[:B // 2] / s2[B // 2:]
print(f"P(S1^2/S2^2 > 6,388): {np.mean(r > 6.388):.4f} "
      f"(teoria F(4,4): 0,05)")
