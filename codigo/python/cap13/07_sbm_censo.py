"""Cap. 13: Censo na árvore e o limiar de Kesten-Stigum."""
# Rótulos +-1 difundidos numa árvore de Galton-Watson Poi(c), com
# c = (a+b)/2 e cópia do rótulo com probabilidade a/(a+b).
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def uk(a, b, k):                             # E[M_k^2] / c^k
    r = (a - b) ** 2 / (2 * (a + b))
    return r ** k + (k if r == 1 else (1 - r ** k) / (1 - r))


def rho2(a, b, k):                           # correlacao^2
    r = (a - b) ** 2 / (2 * (a + b))
    return r ** k / uk(a, b, k)


casos = [(5.5, 0.5), (5.0, 1.0), (4.5, 1.5), (4.0, 2.0)]
print("kappa = (a-b)^2/(2(a+b)); rho_k^2 para k = 1, 4, 8, 30")
for a, b in casos:
    r = (a - b) ** 2 / (2 * (a + b))
    v = [rho2(a, b, k) for k in (1, 4, 8, 30)]
    lim = max(0.0, 1 - 1 / r)
    print(f"{a:4.1f} {b:4.1f}  kappa = {r:5.3f}  "
          + " ".join(f"{x:.3f}" for x in v) + f"  (lim {lim:.3f})")


def poisson(u, m):                           # inversão
    k, p = 0, np.exp(-m)
    F = p
    while u > F:
        k += 1
        p *= m / k
        F += p
    return k


# Monte Carlo: a = 5, b = 1 (c = 3), raiz com rótulo +1, k = 4
a, b, K, R = 5.0, 1.0, 4, 4000
c, q = (a + b) / 2, a / (a + b)
g = Gerador(2027)
sm = s2 = 0.0
for rep in range(R):
    ger = [1]
    for k in range(K):
        nova = []
        for s in ger:
            for j in range(poisson(g.unif(1)[0], c)):
                nova.append(s if g.unif(1)[0] < q else -s)
        ger = nova
    M = sum(ger)
    sm += M
    s2 += M * M
lam = (a - b) / (a + b)
m2 = c ** K * uk(a, b, K)
print(f"\nSimulacao (a = 5, b = 1, k = {K}, {R} arvores):")
print(f"E[sigma M_k]: exato {(c * lam) ** K:.2f}, "
      f"simulado {sm / R:.2f}")
print(f"E[M_k^2]    : exato {m2:.1f}, simulado {s2 / R:.1f}")
print(f"rho_k       : exato {np.sqrt(rho2(a, b, K)):.3f}, simulado "
      f"{(sm / R) / np.sqrt(s2 / R):.3f}")
