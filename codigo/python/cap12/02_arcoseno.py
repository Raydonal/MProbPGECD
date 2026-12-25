"""Cap. 12: Lei do arco-seno: quanto tempo o líder fica na frente?"""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from math import comb  # noqa: E402
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
R, n2 = 4000, 100  # 4000 jogos de 100 lances
X = np.where(g.unif(R * n2) < 0.5, 1, -1).reshape(R, n2)
S = np.cumsum(X, axis=1)
Sant = np.hstack([np.zeros((R, 1)), S[:, :-1]])  # S_{k-1}
L = np.sum(Sant + S > 0, axis=1)  # lances acima de 0
Fr = L / n2


def u(k2):                                   # P(S_{2k} = 0)
    return comb(k2, k2 // 2) / 2 ** k2


k = np.arange(n2 // 2 + 1)
pex = np.array([u(2 * int(j)) * u(n2 - 2 * int(j))
                for j in k])                 # P(L = 2k)
fx = 2 * k / n2


def arco(x):
    return 2 / np.pi * np.arcsin(np.sqrt(x))


print("Fração de tempo positivo em", R, "jogos de", n2, "lances")
print(f"Média da fração                 : {Fr.mean():.4f}")
print(f"{'evento':<32} {'simul.':>8} {'exata':>8} {'arcoseno':>8}")
a = (Fr <= 0.1) | (Fr >= 0.9)
b = (fx <= 0.1) | (fx >= 0.9)
print(f"{'F <= 0,1 ou F >= 0,9':<32} {a.mean():8.4f} "
      f"{pex[b].sum():8.4f} {1 - arco(0.9) + arco(0.1):8.4f}")
a = (Fr >= 0.4) & (Fr <= 0.6)
b = (fx >= 0.4) & (fx <= 0.6)
print(f"{'0,4 <= F <= 0,6':<32} {a.mean():8.4f} "
      f"{pex[b].sum():8.4f} {arco(0.6) - arco(0.4):8.4f}")
a = (Fr == 0) | (Fr == 1)
b = (fx == 0) | (fx == 1)
print(f"{'F = 0 ou F = 1 (nunca troca)':<32} {a.mean():8.4f} "
      f"{pex[b].sum():8.4f} {'-':>8}")
