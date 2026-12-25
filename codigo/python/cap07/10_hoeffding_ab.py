"""Cap. 7: Quantas amostras? Hoeffding em testes A/B e em ML."""
import sys
from math import ceil, exp, log
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def n_hoef(eps, delta, faixa=1.0, k=1):
    return ceil(faixa ** 2 * log(2 * k / delta) / (2 * eps ** 2))


print("Tamanho para |média - p| < eps com prob. >= 1 - delta")
print("  eps  delta  Hoeffding  Chebyshev  normal(TCL)")
for eps, delta in [(0.05, 0.05), (0.02, 0.05), (0.01, 0.05),
                   (0.01, 0.01)]:
    nc = ceil(1 / (4 * eps ** 2 * delta))
    z = {0.05: 1.959964, 0.01: 2.575829}[delta]
    nn = ceil(z ** 2 / (4 * eps ** 2))
    print(f"{eps:5.2f} {delta:6.2f} {n_hoef(eps, delta):10d}"
          f" {nc:10d} {nn:12d}")
# A/B: 2n parcelas independentes, cada uma com amplitude 1/n,
# logo P(|D - d| >= eps) <= 2 exp(-n eps^2)
print("\nTeste A/B, diferença com eps = 0,01, delta = 0,05:")
n_ab = ceil(log(2 / 0.05) / 0.01 ** 2)
print(f"  n por grupo (Hoeffding) = {n_ab}")
print("Acurácia de 100 modelos no mesmo conjunto de teste,")
print(f"  eps = 0,02, delta = 0,05: n = {n_hoef(0.02, 0.05, 1, 100)}"
      f" (um só modelo: {n_hoef(0.02, 0.05)})")

# Simulação: n = 1000, p = 1/2, eps = 0,03
g = Gerador(2027)
n, R, eps = 1000, 1000, 0.03
desvio = np.zeros(R)
for r in range(R):
    desvio[r] = abs(np.mean(g.unif(n) < 0.5) - 0.5)
print(f"\nn = {n}: P(|média - 1/2| >= {eps}) simulada = "
      f"{np.mean(desvio >= eps):.3f}")
print(f"cota de Hoeffding = {2 * exp(-2 * n * eps ** 2):.3f}")
