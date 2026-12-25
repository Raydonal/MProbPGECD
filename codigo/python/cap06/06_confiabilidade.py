"""Cap. 6: Confiabilidade de sistemas em série, paralelo e 2-de-3."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

lam = 1 / 1000          # taxa de falha por hora (média 1000 h)
t = 500.0               # horizonte de missão (h)
g = Gerador(2027)
R = 100000
x = np.sort(-np.log(g.unif(3 * R)).reshape(R, 3) / lam, axis=1)
serie, dois3, paral = x[:, 0], x[:, 1], x[:, 2]
p = np.exp(-lam * t)
exato_R = [p ** 3, 3 * p ** 2 - 2 * p ** 3, 1 - (1 - p) ** 3]
exato_m = [1 / (3 * lam), (1 / 3 + 1 / 2) / lam,
           (1 / 3 + 1 / 2 + 1) / lam]
print("3 componentes Exp(média 1000 h); missão de 500 h")
print("  sistema      vida média (sim/exata)   R(500) (sim/exata)")
for nome, v, r, m in zip(["série", "2-de-3", "paralelo"],
                         [serie, dois3, paral], exato_R, exato_m):
    print(f"  {nome:9s}   {v.mean():7.1f} / {m:7.1f}"
          f"          {np.mean(v > t):.4f} / {r:.4f}")
