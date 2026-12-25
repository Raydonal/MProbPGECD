"""Cap. 8: A média de Cauchy não aprende: estabilidade na prática."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
R = 1000
print(f"Médias de n Cauchy(0,1) iid, {R} réplicas por n")
print("     n   1o quartil   3o quartil   P(|média| > 1)")
for n in [1, 10, 100, 1000]:
    x = np.tan(np.pi * (g.unif(R * n) - 0.5)).reshape(R, n)
    m = np.sort(x.mean(axis=1))
    print(f"{n:6d} {m[249]:12.4f} {m[749]:12.4f}"
          f" {np.mean(np.abs(m) > 1):16.4f}")
print("Teoria (para todo n): quartis -1 e 1; P(|média| > 1) = 0,5")
