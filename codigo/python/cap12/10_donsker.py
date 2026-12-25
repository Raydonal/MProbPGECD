"""Cap. 12: Do passeio aleatório ao movimento browniano (Donsker)."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import binom, norm  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
R, n = 2000, 400  # 2000 passeios de 400 passos
X = np.where(g.unif(R * n) < 0.5, 1, -1).reshape(R, n)
S = np.cumsum(X, axis=1)
M = np.maximum(S.max(axis=1), 0) / np.sqrt(n)  # máximo reescalado
W1 = S[:, -1] / np.sqrt(n)                   # W_n(1)
print(f"{R} passeios de {n} passos, W_n(t) = S_[nt]/sqrt(n)")
print(f"Média e variância de W_n(1): {W1.mean():.4f} e "
      f"{W1.var(ddof=1):.4f}")
# P(max S_k >= 20) exata: P(S_n >= 20) + P(S_n > 20) (reflexão)
k = np.arange(n + 1)
pk = binom.pmf(k, n, 0.5)
sk = 2 * k - n
pex = pk[sk >= 20].sum() + pk[sk > 20].sum()
print(f"P(max W_n >= 1): simulada {np.mean(M >= 1):.4f} ; "
      f"exata {pex:.4f}")
print(f"  limite browniano 2(1 - Phi(1)) = {2 * norm.sf(1):.4f}")
print(f"E(max W_n): simulada {M.mean():.4f} ; limite sqrt(2/pi) = "
      f"{np.sqrt(2 / np.pi):.4f}")
