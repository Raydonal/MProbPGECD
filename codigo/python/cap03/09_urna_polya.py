"""Cap. 3: A urna de Pólya e o limite Beta."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

r0, b0 = 2, 1                       # bolas iniciais: verm., brancas
M, n = 2000, 500                    # urnas e retiradas por urna
g = Gerador(2027)
U = g.unif(M * n).reshape(M, n)     # linha i = urna i
r = np.full(M, float(r0))
b = np.full(M, float(b0))
verm10 = None
for t in range(n):
    sai_v = U[:, t] < r / (r + b)
    if t == 9:
        verm10 = sai_v.copy()
    r += sai_v
    b += ~sai_v
frac = r / (r + b)
a, bb = r0, b0
m_beta = a / (a + bb)
v_beta = a * bb / ((a + bb) ** 2 * (a + bb + 1))
print(f"{M} urnas, {n} retiradas, início ({r0} V, {b0} B)")
print(f"P(10a retirada vermelha): simulada = {verm10.mean():.4f}, "
      f"exata = {r0 / (r0 + b0):.4f}")
print(f"Fração final: média = {frac.mean():.4f} (Beta: {m_beta:.4f})")
print(f"Fração final: var   = {frac.var():.4f} (Beta: {v_beta:.4f})")
print(f"P(fração final < 1/2) = {(frac < 0.5).mean():.4f} "
      f"(Beta(2,1): {0.25:.4f})")
