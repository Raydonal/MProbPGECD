"""Cap. 13: Uma camada de troca de mensagens no modelo de blocos."""
# Atributo x_v = mu*sigma_v + ruido N(0,1); a camada faz a média de
# x sobre o vértice e os vizinhos; classifica-se pelo sinal.
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import norm, poisson  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

mu = 1.0
k = np.arange(80)


def erro_exato(a, b):
    ps, po = poisson.pmf(k, a / 2), poisson.pmf(k, b / 2)
    S, O = np.meshgrid(k, k, indexing="ij")
    z = mu * (1 + S - O) / np.sqrt(1 + S + O)
    return float(np.sum(ps[:, None] * po[None, :] * norm.cdf(-z)))


print(f"Sem o grafo: erro = Phi(-mu) = {norm.cdf(-mu):.4f}")
print("  a    b    erro com uma camada (limite esparso)")
for a, b in [(5, 1), (8, 0), (4, 2), (3, 3), (1, 5)]:
    print(f"{a:3d}  {b:3d}    {erro_exato(a, b):.4f}")

# Homofilia mínima para a camada ajudar, com grau médio c = 3
lo, hi = 0.0, 1.0
for it in range(50):
    m = (lo + hi) / 2
    if erro_exato(3 * (1 + m), 3 * (1 - m)) > norm.cdf(-mu):
        lo = m
    else:
        hi = m
print(f"c = 3: a camada ajuda se lambda = (a-b)/(a+b) > {hi:.3f}")

# Simulação de um modelo de blocos com n = 2000
n = 2000
sig = np.where(np.arange(n) < n // 2, 1.0, -1.0)
iu, ju = np.triu_indices(n, 1)               # pares i < j, por linhas
g = Gerador(2027)
for a, b in [(5, 1), (1, 5)]:
    u = g.unif(len(iu))
    p = np.where(sig[iu] == sig[ju], a / n, b / n)
    e = u < p
    i, j = iu[e], ju[e]
    x = mu * sig + g.normal(n)
    s = x.copy()
    np.add.at(s, i, x[j])
    np.add.at(s, j, x[i])
    d = np.bincount(np.concatenate([i, j]), minlength=n)
    h = s / (1 + d)
    print(f"\nSimulacao a = {a}, b = {b}: {e.sum()} arestas, "
          f"grau medio {2 * e.sum() / n:.3f}")
    print(f"erro sem o grafo = {np.mean(np.sign(x) != sig):.4f}, "
          f"com uma camada = {np.mean(np.sign(h) != sig):.4f}")
