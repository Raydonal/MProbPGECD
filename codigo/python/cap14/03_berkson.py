"""Cap. 14: Viés de colisor: talento, contatos e contratação."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027); n = 20000
x = g.normal(n)                        # talento
z = g.normal(n)                        # rede de contatos
e = g.normal(n)                        # ruído da avaliação
s = x + z + e                          # nota do processo seletivo
corte = np.sort(s)[int(np.ceil(0.9 * n)) - 1]
sel = s > corte                        # contrata os 10% melhores


def cor(a, b):
    return np.corrcoef(a, b)[0, 1]


def resid(v, w):
    W = np.column_stack([np.ones(len(w)), w])
    return v - W @ np.linalg.lstsq(W, v, rcond=None)[0]


print(f"Cor(talento, contatos) na população : {cor(x, z):7.4f}")
print(f"Cor(talento, contatos) contratados  : "
      f"{cor(x[sel], z[sel]):7.4f}")
# Condicionar no colisor S = X + Z + e (Var e = 1): teoria -1/2
print(f"Cor parcial dado S (simulada)       : "
      f"{cor(resid(x, s), resid(z, s)):7.4f}")
print(f"Cor parcial dado S (teórica)        : {-0.5:7.4f}")
# Ajustar pelo colisor num modelo de regressão
W = np.column_stack([np.ones(n), x, s])
b = np.linalg.lstsq(W, z, rcond=None)[0][1]
print(f"Coef. de X em Z ~ X + S (verdade 0) : {b:7.4f}")
