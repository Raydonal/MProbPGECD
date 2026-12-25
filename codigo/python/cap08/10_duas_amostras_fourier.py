"""Cap. 8: Teste de duas amostras com atributos de Fourier."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
n, D, B, gam = 1000, 200, 500, 2.0
x = g.normal(n)                        # N(0, 1)
u = g.unif(n) - 0.5                    # Laplace com variância 1
y = -np.sign(u) * np.log(1 - 2 * np.abs(u)) / np.sqrt(2)
x2 = g.normal(n)                       # outra amostra N(0, 1)
w = gam * g.normal(D)                  # frequências ~ N(0, gam^2)
b = 2 * np.pi * g.unif(D)              # fases ~ U(0, 2 pi)


def feat(v):
    """z(v) = raiz(2/D) cos(w v + b): uma linha por ponto."""
    return np.sqrt(2 / D) * np.cos(np.outer(v, w) + b)


def mmd2(a, c):
    """MMD^2 (estatística V) com o núcleo exp(-gam^2 d^2 / 2)."""
    def k(p, q):
        return np.exp(-gam ** 2 * np.subtract.outer(p, q) ** 2 / 2)
    return k(a, a).mean() + k(c, c).mean() - 2 * k(a, c).mean()


def est(z, idx):
    d = z[idx[:n]].mean(axis=0) - z[idx[n:]].mean(axis=0)
    return np.sum(d ** 2)


def teste(a, c, nome):
    z = feat(np.r_[a, c])
    obs = est(z, np.arange(2 * n))
    maior = 0
    for r in range(B):
        maior += est(z, np.argsort(g.unif(2 * n))) >= obs
    print(f"{nome}: média {c.mean():7.4f}, variância"
          f" {c.var(ddof=1):6.4f}")
    print(f"  MMD^2 exato = {mmd2(a, c):.5f},"
          f" com atributos = {obs:.5f}")
    print(f"  valor-p ({B} permutações) ="
          f" {(maior + 1) / (B + 1):.4f}")


print(f"n = {n} por amostra, D = {D} atributos, gama = {gam}")
print(f"Amostra X ~ N(0,1): média {x.mean():7.4f},"
      f" variância {x.var(ddof=1):6.4f}")
teste(x, y, "Y ~ Laplace")
teste(x, x2, "Y ~ N(0,1) ")
