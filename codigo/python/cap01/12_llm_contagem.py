"""Cap. 1: Contagem em modelos de linguagem (pass@k, n-gramas)."""
import sys
from math import comb, expm1, exp, log1p
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def passk(n, c, k):
    return 1 - comb(n - c, k) / comb(n, k)


def ingenuo(n, c, k):
    return 1 - (1 - c / n) ** k


print("1. pass@k com n = 20 tentativas e c = 3 corretas")
n, c = 20, 3
for k in [1, 5, 10]:
    print(f"k = {k:2d}: não viesado = {passk(n, c, k):.4f},"
          f" ingênuo = {ingenuo(n, c, k):.4f}")

print("\n2. Médias exatas sob o modelo (n = 20, p = 0,10)")
p = 0.10
b = [comb(n, j) * p ** j * (1 - p) ** (n - j) for j in range(n + 1)]
for k in [1, 5, 10]:
    alvo = 1 - (1 - p) ** k
    m1 = sum(b[j] * passk(n, j, k) for j in range(n + 1))
    m2 = sum(b[j] * ingenuo(n, j, k) for j in range(n + 1))
    print(f"k = {k:2d}: alvo = {alvo:.4f}, não viesado = {m1:.4f},"
          f" ingênuo = {m2:.4f}")

print("\n3. Monte Carlo: 20000 réplicas do experimento")
R = 20000
g = Gerador(2027)
u = g.unif(R * n).reshape(R, n)
cs = (u < p).sum(axis=1)
for k in [1, 5, 10]:
    m1 = np.mean([passk(n, int(j), k) for j in cs])
    m2 = np.mean([ingenuo(n, int(j), k) for j in cs])
    print(f"k = {k:2d}: não viesado = {m1:.4f}, ingênuo = {m2:.4f}")

print("\n4. n-gramas: V = 10^4 tipos, M = 10^9 ocorrências")
V, M = 10 ** 4, 10 ** 9
print(" n      N = V^n     M/N   P(novo não visto)  distintos")
for ng in [1, 2, 3]:
    N = V ** ng
    q = exp(M * log1p(-1 / N))
    dist = -N * expm1(M * log1p(-1 / N))
    print(f" {ng} {N:12.0e} {M / N:7.0e} {q:15.4g} {dist:14.6g}")
N = V ** 3
print(f"distintos (n = 3): "
      f"{-N * expm1(M * log1p(-1 / N)):.10g}")
print(f"cota inferior M - C(M,2)/N (n = 3): "
      f"{M - M * (M - 1) / (2 * N):.10g}")
print(f"fração dos trigramas vistos <= M/N = {M / N:.4f}")
