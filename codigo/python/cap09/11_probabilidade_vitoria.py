"""Cap. 9: Probabilidade de vitória durante uma partida."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import binom  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Partida com T = 101 posses; cada posse soma +1 ou -1 ao saldo D_t
# de A com prob. 1/2. p_t = P(D_T > 0 | D_t) é um martingal.
T = 101


def prob_vitoria(D, t):
    k = T - t
    return 1 - binom.cdf(np.floor((k - D) / 2), k, 0.5)


g = Gerador(2027)
M = 5000
u = g.unif(M * T).reshape(M, T)
D = np.cumsum(np.where(u < 0.5, 1, -1), axis=1)
D = np.hstack([np.zeros((M, 1)), D])
p = np.column_stack([prob_vitoria(D[:, t], t) for t in range(T + 1)])
venceu = D[:, T] > 0
print(f"{M} partidas de {T} posses")
print(f"p no intervalo (t = 50, saldo +6): {prob_vitoria(6, 50):.4f}")
print(f"Média de p_t: t = 0: {p[:, 0].mean():.3f}; "
      f"t = 50: {p[:, 50].mean():.3f}; t = 100: "
      f"{p[:, 100].mean():.3f}")
inc = p[:, 1:] - p[:, :-1]
print(f"Média dos incrementos p_(t+1) - p_t: {inc.mean():.5f}")
print("Calibração em t = 50:")
print("  faixa de p_50   partidas  média p_50  fração vitórias")
cortes = [0, 0.2, 0.4, 0.6, 0.8, 1.0001]
for a, b in zip(cortes[:-1], cortes[1:]):
    s = (p[:, 50] >= a) & (p[:, 50] < b)
    print(f"  [{a:.1f}, {min(b, 1):.1f})     {np.sum(s):8d}"
          f" {p[s, 50].mean():11.3f} {venceu[s].mean():16.3f}")
