"""Cap. 6: Box-Muller e o método polar."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
n = 100000
u = g.unif(2 * n).reshape(n, 2)
r = np.sqrt(-2 * np.log(u[:, 0]))
z1 = r * np.cos(2 * np.pi * u[:, 1])
z2 = r * np.sin(2 * np.pi * u[:, 1])
print(f"Box-Muller com {n} pares")
print(f"  médias          = {z1.mean():7.4f} {z2.mean():7.4f}")
print(f"  desvios-padrão  = {z1.std():7.4f} {z2.std():7.4f}")
print(f"  correlação      = {np.corrcoef(z1, z2)[0, 1]:7.4f}")
print(f"  P(|Z1| <= 1)    = {np.mean(np.abs(z1) <= 1):.4f}  (0,6827)")
p196 = np.mean(np.abs(z2) <= 1.96)
print(f"  P(|Z2| <= 1,96) = {p196:.4f}  (0,9500)")
q = z1 ** 2 + z2 ** 2
print(f"  P(Z1^2+Z2^2 > 4)= {np.mean(q > 4):.4f}  "
      f"(exp(-2) = {np.exp(-2):.4f})")

# Método polar de Marsaglia: aceita pontos no disco unitário
v = 2 * g.unif(2 * n).reshape(n, 2) - 1
s = (v ** 2).sum(axis=1)
ok = (s < 1) & (s > 0)
fat = np.sqrt(-2 * np.log(s[ok]) / s[ok])
w1 = v[ok, 0] * fat
print("\nMétodo polar")
print(f"  taxa de aceitação = {ok.mean():.4f}  "
      f"(pi/4 = {np.pi / 4:.4f})")
print(f"  P(|W1| <= 1)      = {np.mean(np.abs(w1) <= 1):.4f}")
