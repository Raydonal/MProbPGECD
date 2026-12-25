"""Cap. 10: Seguros e o princípio da mutualidade."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

from scipy.stats import norm  # noqa: E402

p, media = 0.02, 10000.0       # P(sinistro) e média (exponencial)
mu = p * media                 # perda esperada por apólice
premio = 1.1 * mu              # carregamento de 10%
sd = np.sqrt(p * 2 * media**2 - mu**2)
print(f"perda esperada por apólice = {mu:.0f}; prêmio = {premio:.0f}")
print(f"desvio-padrão da perda por apólice = {sd:.1f}")

g = Gerador(2027)
R = 200


def carteira(N):
    """Perda média por apólice numa carteira de N apólices."""
    u = g.unif(N)
    k = int(np.sum(u < p))
    return np.sum(-media * np.log(g.unif(k))) / N


print("\n      N  perda média  dp entre réplicas  P(ruína) sim.  TCL")
for N in [100, 1000, 10000]:
    L = np.array([carteira(N) for _ in range(R)])
    tcl = norm.sf((premio - mu) * np.sqrt(N) / sd)
    print(f"{N:7d} {L.mean():12.1f} {L.std(ddof=1):18.1f}"
          f" {np.mean(L > premio):14.3f} {tcl:6.3f}")
print("\nP(ruína) pelo TCL para carteiras maiores")
for N in [100000, 1000000]:
    pr = norm.sf((premio - mu) * np.sqrt(N) / sd)
    print(f"N = {N:7d}: {pr:.2e}")
