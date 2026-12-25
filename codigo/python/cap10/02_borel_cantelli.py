"""Cap. 10: Borel-Cantelli: eventos de probabilidade 1/n e 1/n^2."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
N = 100000
n = np.arange(1, N + 1)
print("Eventos independentes A_n = {U_n < 1/n} e B_n = {U_n < 1/n^2}")
print(f"E[# A_n até N] = {np.sum(1 / n):.3f}   "
      f"E[# B_n até N] = {np.sum(1 / n**2):.3f}")
print("traj.  #A_n  último A_n   #B_n  último B_n")
for t in range(1, 6):
    u = g.unif(N)
    a = n[u < 1 / n]
    b = n[u < 1 / n**2]
    print(f"{t:5d} {len(a):5d} {a.max():11d} {len(b):6d}"
          f" {b.max():11d}")
