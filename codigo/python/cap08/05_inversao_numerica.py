"""Cap. 8: Densidades e probabilidades pela fórmula de inversão."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402


def trapezio(t, ft):
    h = t[1] - t[0]
    return h * (ft.sum() - 0.5 * (ft[0] + ft[-1]))


# Mistura 0,6 N(-1,5; 0,6^2) + 0,4 N(1,5; 0,6^2)
w, mu, s = 0.6, 1.5, 0.6


def re_integrando(t, x):
    """Re[e^{-itx} phi(t)] para a mistura."""
    return np.exp(-s ** 2 * t ** 2 / 2) * (
        w * np.cos(t * (x + mu)) + (1 - w) * np.cos(t * (x - mu)))


def dens(x):
    def nd(z):
        return np.exp(-z ** 2 / 2) / np.sqrt(2 * np.pi)
    return (w * nd((x + mu) / s) + (1 - w) * nd((x - mu) / s)) / s


print("Densidade da mistura por inversão truncada em |t| <= T")
print("     x    T = 1    T = 2    T = 4    T = 8    exata")
for x in [-1.5, 0.0, 1.5]:
    linha = f"{x:6.1f}"
    for T in [1, 2, 4, 8]:
        t = np.linspace(0, T, 8001)
        linha += f" {trapezio(t, re_integrando(t, x)) / np.pi:8.4f}"
    print(linha + f" {dens(x):8.4f}")

# Poisson(2): P(X = k) = (1/2pi) int_{-pi}^{pi} e^{-itk} phi(t) dt
lam = 2.0
t = np.linspace(0, np.pi, 2001)
print("\nPoisson(2) por inversão na rede dos inteiros")
print(" k   inversão     exata")
pk = np.exp(-lam)
for k in range(6):
    ft = (np.exp(lam * (np.cos(t) - 1))
          * np.cos(lam * np.sin(t) - t * k))
    print(f"{k:2d} {trapezio(t, ft) / np.pi:10.6f} {pk:9.6f}")
    pk *= lam / (k + 1)
