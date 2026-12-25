"""Cap. 10: Quando a lei falha: médias de Cauchy e de normais."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
N = 100000
c = np.tan(np.pi * (g.unif(N) - 0.5))        # Cauchy padrão
z = g.normal(N)                              # N(0, 1)
mc = np.cumsum(c) / np.arange(1, N + 1)
mz = np.cumsum(z) / np.arange(1, N + 1)
print("       n   média Cauchy   média normal")
for k in [10, 100, 1000, 10000, 100000]:
    print(f"{k:8d} {mc[k - 1]:14.4f} {mz[k - 1]:14.4f}")
print(f"maior |X_i| Cauchy: {np.max(np.abs(c)):.1f}")

# A média de n Cauchy é Cauchy: P(|media| > 1) = 1/2 para todo n
R = 2000
print("\nP(|média| > 1) em 2000 réplicas (Cauchy: 0,5 exato)")
for k in [1, 10, 100]:
    m = np.array([np.mean(np.tan(np.pi * (g.unif(k) - 0.5)))
                  for _ in range(R)])
    print(f"n = {k:3d}: {np.mean(np.abs(m) > 1):.3f}")
