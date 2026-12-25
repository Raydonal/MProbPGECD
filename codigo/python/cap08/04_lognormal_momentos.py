"""Cap. 8: Momentos não determinam a lognormal (exemplo de Heyde)."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402


def trapezio(y, fy):
    h = y[1] - y[0]
    return h * (fy.sum() - 0.5 * (fy[0] + fy[-1]))


# X = e^Y, Y ~ N(0,1); a densidade perturbada em escala log é
# phi(y) * (1 + eps * sin(2 pi y))
eps = 0.5
y = np.linspace(-20, 25, 45001)
phi = np.exp(-y ** 2 / 2) / np.sqrt(2 * np.pi)
print("Momentos E(X^k): lognormal e lognormal perturbada (eps = 0,5)")
print(" k     exato e^(k^2/2)      lognormal      perturbada")
for k in range(1, 6):
    a = trapezio(y, np.exp(k * y) * phi)
    bb = trapezio(y, np.exp(k * y) * phi
                  * (1 + eps * np.sin(2 * np.pi * y)))
    print(f"{k:2d} {np.exp(k ** 2 / 2):18.4f} {a:14.4f} {bb:15.4f}")
print("\nAs densidades diferem: em x = e^(1/4) (y = 1/4)")
f1 = np.exp(-1 / 32) / np.sqrt(2 * np.pi) / np.exp(0.25)
print(f"  f(x) = {f1:.4f}   f_eps(x) = {f1 * (1 + eps):.4f}")

print("\nE(e^(0,1 X) ; X <= L) cresce sem limite (log10):")
t = 0.1
for L in [50, 100, 200, 400, 800]:
    yy = np.linspace(-20, np.log(L), 200001)
    ff = np.exp(t * np.exp(yy) - yy ** 2 / 2) / np.sqrt(2 * np.pi)
    print(f"  L = {L:3d}   log10 = {np.log10(trapezio(yy, ff)):7.2f}")
