"""Cap. 2: A moeda infinita e a expansão binária de U(0,1)."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
M = 10000
# (a) de U(0,1) para a moeda: dígitos binários de u
u = g.unif(M)
b = np.array([np.floor(u * 2 ** k) % 2 for k in range(1, 21)]).T
print("(a) dígitos binários de U ~ U(0,1)")
print(f"freq(b1 = 1)       = {b[:, 0].mean():.4f}  (1/2)")
print(f"freq(b2 = 1)       = {b[:, 1].mean():.4f}  (1/2)")
print(f"freq(b20 = 1)      = {b[:, 19].mean():.4f}  (1/2)")
f10 = np.mean((b[:, 0] == 1) & (b[:, 1] == 0))
print(f"freq(b1=1, b2=0)   = {f10:.4f}  (1/4)")
f101 = np.mean((b[:, 0] == 1) & (b[:, 1] == 0) & (b[:, 2] == 1))
print(f"freq(b1b2b3 = 101) = {f101:.4f}  (1/8)")
# (b) da moeda para U(0,1): 30 lançamentos honestos
c = (g.unif(M * 30) < 0.5).reshape(M, 30)
U = c @ (0.5 ** np.arange(1, 31))
print("(b) U = soma b_k 2^-k com 30 lançamentos")
for t in [0.1, 0.3, 0.5, 0.9]:
    print(f"freq(U <= {t:.1f}) = {np.mean(U <= t):.4f}")
