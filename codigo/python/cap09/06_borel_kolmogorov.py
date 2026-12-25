"""Cap. 9: O paradoxo de Borel-Kolmogorov no disco."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Ponto uniforme no disco unitário; condicionamos ao diâmetro
# horizontal {Y = 0} de dois jeitos diferentes.
g = Gerador(2027)
n, eps = 400000, 0.02
u = g.unif(2 * n).reshape(n, 2)
r = np.sqrt(u[:, 0])
th = 2 * np.pi * u[:, 1]
X, Y = r * np.cos(th), r * np.sin(th)

faixa = np.abs(Y) < eps
setor = np.abs(np.sin(th)) < np.sin(eps)
print(f"{n} pontos, eps = {eps}")
print("                pontos   E|X|   P(|X|>1/2)")
for nome, s, t1, t2 in [("faixa |Y|<eps", faixa, "1/2", "1/2"),
                        ("setor |th|<eps", setor, "2/3", "3/4")]:
    print(f"{nome:15s} {np.sum(s):6d} {np.mean(np.abs(X[s])):6.3f}"
          f" {np.mean(np.abs(X[s]) > 0.5):9.3f}")
    print(f"{'  teoria':15s} {'':6s} {t1:>6s} {t2:>9s}")
