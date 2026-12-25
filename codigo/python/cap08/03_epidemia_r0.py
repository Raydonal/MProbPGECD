"""Cap. 8: Extinção de cadeias de transmissão e superespalhamento."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def G_poi(s, R0):
    return np.exp(R0 * (s - 1))


def G_bn(s, R0, k):
    return (1 + R0 * (1 - s) / k) ** (-k)


def ponto_fixo(G, it=5000):
    q = 0.0
    for _ in range(it):
        q = G(q)
    return q


print("Probabilidade de extinção q, filhos ~ Poisson(R0)")
for R0 in [0.8, 1.2, 1.63, 2.5, 3.0]:
    q = ponto_fixo(lambda s: G_poi(s, R0))
    print(f"  R0 = {R0:4.2f}   q = {q:.4f}")
R0 = 1.63
print(f"\nR0 = {R0} (SARS), filhos ~ BN(média R0, dispersão k)")
for k in [0.16, 0.5, 1.0, 10.0]:
    q = ponto_fixo(lambda s: G_bn(s, R0, k))
    print(f"  k = {k:5.2f}   q = {q:.4f}   P(0 filhos) ="
          f" {G_bn(0.0, R0, k):.4f}")


def tabela_bn(R0, k, xmax=4000):
    p = np.empty(xmax + 1)
    p[0] = (k / (k + R0)) ** k
    for x in range(xmax):
        p[x + 1] = p[x] * (x + k) / (x + 1) * R0 / (k + R0)
    return p


p = tabela_bn(R0, 0.16)
x = np.arange(len(p))
cauda = np.cumsum((x * p)[::-1])[::-1] / R0
xs = int(np.max(np.where(cauda >= 0.8)[0]))
print(f"\nSuperespalhamento (k = 0,16): os {100 * p[xs:].sum():.1f}%"
      f" que infectam >= {xs}")
print(f"  causam {100 * cauda[xs]:.1f}% das transmissões")

# Simulação de cadeias com o gerador portátil
cdf = np.cumsum(p)
g = Gerador(2027)
R, ger, teto = 3000, 50, 200
extinta = 0
for r in range(R):
    z = 1
    for n in range(ger):
        u = g.unif(z)
        z = int(np.searchsorted(cdf, u, side="left").sum())
        if z == 0 or z > teto:
            break
    extinta += (z == 0)
q = ponto_fixo(lambda s: G_bn(s, R0, 0.16))
print(f"\nSimulação de {R} cadeias BN(1,63; 0,16)")
print(f"  fração extinta = {extinta / R:.4f}  (teoria {q:.4f})")
