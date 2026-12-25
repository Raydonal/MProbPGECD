"""Cap. 9: Soma aleatória de sinistros e a variância total."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def poisson(u, lam):
    """Poisson por inversão (lam escalar ou do tamanho de u)."""
    lam = np.broadcast_to(np.asarray(lam, float), u.shape)
    p = np.exp(-lam)
    F = p.copy()
    N = np.zeros(u.shape, dtype=int)
    for k in range(1, 200):
        ativo = u > F
        if not ativo.any():
            break
        N = N + ativo
        p = p * lam / k
        F = F + p
    return N


# N ~ Poi(3) sinistros por apólice; valores Exp com média 2 (R$ mil)
g = Gerador(2027)
R, lam, mu = 20000, 3.0, 2.0
N = poisson(g.unif(R), lam)
valores = -mu * np.log(g.unif(int(N.sum())))
S = np.bincount(np.repeat(np.arange(R), N), weights=valores,
                minlength=R)

vS = np.mean((S - S.mean())**2)
vE = np.mean((mu * N - mu * N.mean())**2)
print(f"{R} apólices, N ~ Poi({lam:.0f}), valor médio {mu:.0f}")
print(f"E[S]          simulado {S.mean():7.3f}  teoria  6")
print(f"Var(S)        simulado {vS:7.3f}  teoria 24")
print(f"Var(E[S|N])   simulado {vE:7.3f}  teoria 12")
print(f"E[Var(S|N)]   simulado {vS - vE:7.3f}  teoria 12")
print(f"P(S = 0)      simulado {np.mean(S == 0):7.4f}"
      f"  teoria {np.exp(-lam):.4f}")
print(f"Quantil 99%   simulado {np.quantile(S, 0.99):7.2f}")
