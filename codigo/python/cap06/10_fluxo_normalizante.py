"""Cap. 6: Um fluxo normalizante e a fórmula do Jacobiano."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

c, b = 0.5, 0.5
# T(z1, z2) = (z1, z2 exp(c z1) + b z1^2), det J_T = exp(c z1)


def dens(x1, x2, jac=True):
    """Densidade de X = T(Z) pela mudança de variáveis."""
    z1 = x1
    z2 = (x2 - b * x1 ** 2) * np.exp(-c * x1)
    phi = np.exp(-(z1 ** 2 + z2 ** 2) / 2) / (2 * np.pi)
    return phi * np.exp(-c * x1) if jac else phi


h = 0.02
x1 = np.arange(-8, 8, h) + h / 2
x2 = np.arange(-30, 70, h) + h / 2
X1, X2 = np.meshgrid(x1, x2, indexing="ij")
f = dens(X1, X2)
print("Integral numérica da densidade (grade 0,02)")
print(f"  com o Jacobiano:  {f.sum() * h * h:.4f}")
sem = dens(X1, X2, jac=False).sum() * h * h
print(f"  sem o Jacobiano:  {sem:.4f}   "
      f"(teoria: exp(c^2/2) = {np.exp(c ** 2 / 2):.4f})")
reg = (X1 > 1) & (X2 > 1)
p_num = f[reg].sum() * h * h

g = Gerador(2027)
n = 100000
z = g.normal(2 * n).reshape(n, 2)
y1 = z[:, 0]
y2 = z[:, 1] * np.exp(c * z[:, 0]) + b * z[:, 0] ** 2
print("\nP(X1 > 1, X2 > 1)")
print(f"  pela densidade (grade): {p_num:.4f}")
print(f"  por simulação ({n}):  {np.mean((y1 > 1) & (y2 > 1)):.4f}")
print("\nAjuste da escala s em T_s(z) = (z1, s z2 e^(c z1) + b z1^2)")
print("  (amostra gerada com s = 1): log-verossimilhança média")
print("     s    com Jacobiano   sem Jacobiano")
for s in (0.5, 1.0, 2.0, 4.0):
    z2 = (y2 - b * y1 ** 2) * np.exp(-c * y1) / s
    lz = -np.log(2 * np.pi) - (y1 ** 2 + z2 ** 2) / 2
    lj = lz - c * y1 - np.log(s)
    print(f"  {s:4.1f}      {lj.mean():8.4f}       {lz.mean():8.4f}")
