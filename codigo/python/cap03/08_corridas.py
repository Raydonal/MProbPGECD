"""Cap. 3: A maior corrida de caras em n lançamentos."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
reps, kmax = 20, 14
n = 2 ** kmax
res = np.zeros((reps, kmax - 3))
for r in range(reps):
    x = g.unif(n) < 0.5
    corr = np.zeros(n, dtype=int)
    atual = 0
    for i in range(n):
        atual = atual + 1 if x[i] else 0
        corr[i] = atual
    mx = np.maximum.accumulate(corr)
    for j, k in enumerate(range(4, kmax + 1)):
        res[r, j] = mx[2 ** k - 1]
print(f"{reps} sequências de {n} lançamentos")
print("    n   log2(n)  maior corrida média  min  max")
for j, k in enumerate(range(4, kmax + 1)):
    v = res[:, j]
    print(f"{2**k:5d}  {k:6d}  {v.mean():18.2f}  {v.min():3.0f}"
          f"  {v.max():3.0f}")
