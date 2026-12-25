"""Cap. 9: A razão de verossimilhança é um martingal sob H0."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Dados N(0,1) (H0 verdadeira); alternativa N(theta, 1).
# L_t = exp(theta S_t - t theta^2 / 2).
g = Gerador(2027)
caminhos, n, theta = 10000, 40, 0.5
z = g.normal(caminhos * n).reshape(caminhos, n)
t = np.arange(1, n + 1)
L = np.exp(theta * np.cumsum(z, axis=1) - t * theta**2 / 2)
print(f"{caminhos} caminhos, theta = {theta}")
print("   t  média L_t  mediana L_t  P(L_t < 0,1)")
for k in [1, 5, 10, 20, 40]:
    c = L[:, k - 1]
    print(f"{k:4d} {c.mean():10.3f} {np.median(c):12.4f}"
          f" {np.mean(c < 0.1):13.3f}")
alto = np.mean(L.max(axis=1) >= 20)
print(f"P(max L_t >= 20) = {alto:.4f}  (Ville: <= 0.05)")
