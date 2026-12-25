"""Cap. 14: O melhor preditor não é um modelo causal."""
# Z -> X -> Y e Z -> Y: X = Z + eX, Y = X + 2Z + eY. Risco (EQM) de
# três modelos sob observação e sob a intervenção X ~ N(0, 2).
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
n = 50000


def amostra(intervir):
    e = g.normal(3 * n).reshape(n, 3)
    z, ex, ey = e[:, 0], e[:, 1], e[:, 2]
    x = np.sqrt(2) * ex if intervir else z + ex
    return z, x, x + 2 * z + ey


z, x, y = amostra(False)                      # treino observacional
A1 = np.column_stack([np.ones(n), x])
b1 = np.linalg.lstsq(A1, y, rcond=None)[0]
A2 = np.column_stack([np.ones(n), x, z])
b2 = np.linalg.lstsq(A2, y, rcond=None)[0]
print(f"Y ~ X    : intercepto {b1[0]:+.3f}, inclinacao {b1[1]:.3f}")
print(f"Y ~ X + Z: coeficientes X {b2[1]:.3f}, Z {b2[2]:.3f}")
print("\nEQM em dados novos      observacao   intervencao   teoria")
teo = {"preditor Y ~ X": (3, 7), "causal E[Y|do(x)] = x": (5, 5),
       "estrutural Y ~ X + Z": (1, 1)}
res = {}
for k, intervir in enumerate([False, True]):
    z, x, y = amostra(intervir)
    res.setdefault("preditor Y ~ X", []).append(
        np.mean((y - b1[0] - b1[1] * x) ** 2))
    res.setdefault("causal E[Y|do(x)] = x", []).append(
        np.mean((y - x) ** 2))
    res.setdefault("estrutural Y ~ X + Z", []).append(
        np.mean((y - b2[0] - b2[1] * x - b2[2] * z) ** 2))
for m in res:
    print(f"{m:22s}  {res[m][0]:10.3f}   {res[m][1]:11.3f}"
          f"   {teo[m][0]} e {teo[m][1]}")
