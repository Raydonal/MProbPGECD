"""Cap. 9: Regressão na normal bivariada: E[Y|X] = rho X."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
n, rho = 5000, 0.7
z = g.normal(2 * n).reshape(n, 2)
X = z[:, 0]
Y = rho * X + np.sqrt(1 - rho**2) * z[:, 1]

print(f"n = {n}, rho = {rho}")
print("Médias locais de Y para |X - x0| < 0.1:")
print("    x0   pontos  média de Y   rho*x0")
for x0 in [-1.5, -0.5, 0.5, 1.5]:
    s = np.abs(X - x0) < 0.1
    print(f"{x0:6.1f} {np.sum(s):8d} {np.mean(Y[s]):11.3f}"
          f" {rho * x0:8.3f}")

print("Erro quadrático médio de cada previsor de Y:")
print(f"  constante E[Y] = 0 : {np.mean(Y**2):.4f} (teoria 1)")
print(f"  ingênuo  Y ~ X     : {np.mean((Y - X)**2):.4f}"
      f" (teoria {2 - 2 * rho:.2f})")
print(f"  E[Y|X] = rho X     : {np.mean((Y - rho * X)**2):.4f}"
      f" (teoria {1 - rho**2:.2f})")

cxy = np.mean((X - X.mean()) * (Y - Y.mean()))
bx = cxy / np.mean((X - X.mean())**2)
by = cxy / np.mean((Y - Y.mean())**2)
print(f"Inclinação de Y sobre X: {bx:.3f}")
print(f"Inclinação de X sobre Y: {by:.3f}")
