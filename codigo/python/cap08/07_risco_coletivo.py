"""Cap. 8: Risco coletivo: Poisson composta e recursão de Panjer."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

lam = 3.0                                    # sinistros por ano
y = np.array([0.30, 0.25, 0.20, 0.15, 0.10])  # P(Y = j), j = 1..5
j = np.arange(1, 6)
EY, EY2, EY3 = (j * y).sum(), (j ** 2 * y).sum(), (j ** 3 * y).sum()
k1, k2, k3 = lam * EY, lam * EY2, lam * EY3   # cumulantes de S
print("Cumulantes de S (unidade: R$ 10 mil)")
print(f"  E(S) = {k1:.2f}  Var(S) = {k2:.2f}"
      f"  assimetria = {k3 / k2 ** 1.5:.4f}")

# Panjer: s f(s) = lam * sum_j j y_j f(s - j)
smax = 80
f = np.zeros(smax + 1)
f[0] = np.exp(-lam)
for s in range(1, smax + 1):
    jj = j[j <= s]
    f[s] = lam / s * np.sum(jj * y[jj - 1] * f[s - jj])
F = np.cumsum(f)
print(f"Panjer: soma das probabilidades = {F[-1]:.6f}")
print(f"  P(S = 0) = {f[0]:.4f}   P(S > 15) = {1 - F[15]:.4f}"
      f"   P(S > 20) = {1 - F[20]:.4f}")
for a in [0.95, 0.995]:
    print(f"  quantil {a}: {int(np.argmax(F >= a))}")

# Simulação com o gerador portátil
g = Gerador(2027)
R = 20000
cdfN = np.cumsum(np.exp(-lam) * np.cumprod(
    np.r_[1.0, lam / np.arange(1, 40)]))
cdfY = np.cumsum(y)
S = np.zeros(R)
for r in range(R):
    n = int(np.searchsorted(cdfN, g.unif(1)[0], side="left"))
    if n > 0:
        S[r] = np.sum(np.searchsorted(cdfY, g.unif(n),
                                      side="left") + 1)
print(f"\nSimulação ({R} anos): média = {S.mean():.4f},"
      f" variância = {S.var(ddof=1):.3f}")
print(f"  P(S > 15) = {np.mean(S > 15):.4f}"
      f"   P(S > 20) = {np.mean(S > 20):.4f}")
