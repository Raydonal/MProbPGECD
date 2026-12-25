"""Cap. 9: Esperança condicional em partições cada vez mais finas."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Omega = [0, 1) com a medida de Lebesgue e X(w) = w^2.
# G_k: sigma-álgebra gerada pelos 2^k intervalos diádicos.


def media_celula(a, b):
    """Média de w^2 no intervalo [a, b)."""
    return (a * a + a * b + b * b) / 3


print("E[X | G_1] (exato):")
for a, b in [(0.0, 0.5), (0.5, 1.0)]:
    print(f"  w em [{a:.1f}, {b:.1f}): {media_celula(a, b):.4f}")

print("Erro quadrático E[(X - E[X|G_k])^2]:")
for k in range(6):
    m = 2 ** k
    a = np.arange(m) / m
    b = a + 1 / m
    c = media_celula(a, b)
    eqm = np.sum((b**5 - a**5) / 5 - (b - a) * c**2)
    print(f"  k = {k} ({m:2d} células): {eqm:.5f}")

g = Gerador(2027)
w = g.unif(20000)
x = w**2
cel = np.floor(4 * w)
print("Monte Carlo (n = 20000), células de G_2:")
for j in range(4):
    sim = np.mean(x[cel == j])
    ex = media_celula(j / 4, (j + 1) / 4)
    print(f"  célula {j + 1}: simulado {sim:.4f}  exato {ex:.4f}")

ecg = media_celula(cel / 4, (cel + 1) / 4)
A = w < 0.5
print("Propriedade definidora com A = [0, 1/2):")
print(f"  E[X 1_A]        = {np.mean(x * A):.4f}  (exato 0.0417)")
print(f"  E[E[X|G_2] 1_A] = {np.mean(ecg * A):.4f}")
