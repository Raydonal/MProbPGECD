"""Cap. 11: Método delta: a raiz estabiliza a variância da Poisson."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def poisson_inv(u, lam):
    """Poisson por inversão, a partir de uniformes."""
    x = np.empty(len(u))
    for i, ui in enumerate(u):
        k, pk = 0, np.exp(-lam)
        F = pk
        while ui > F:
            k += 1
            pk *= lam / k
            F += pk
        x[i] = k
    return x


g = Gerador(2027)
n, R = 50, 2000
print(f"n = {n}, {R} replicas de cada media amostral")
print("lambda   n*Var(media)   4n*Var(raiz(media))")
for lam in (1, 4, 16, 64):
    x = poisson_inv(g.unif(R * n), lam).reshape(R, n)
    m = x.mean(axis=1)
    print(f"{lam:6d}   {n * m.var(ddof=1):12.3f}"
          f"   {4 * n * np.sqrt(m).var(ddof=1):12.3f}")
