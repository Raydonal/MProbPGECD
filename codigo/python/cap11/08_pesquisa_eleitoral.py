"""Cap. 11: Pesquisa eleitoral e margem de erro."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import norm  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

z = norm.ppf(0.975)
print("Margem de erro (95%, pior caso p = 1/2), em p.p.")
for n in (400, 1000, 2000, 3000, 10000):
    print(f"  n = {n:5d}: +/- {100 * z * np.sqrt(0.25 / n):.1f} p.p.")
for e in (0.03, 0.02, 0.01):
    print(f"Margem de {100 * e:.0f} p.p. exige n = "
          f"{int(np.ceil(z ** 2 * 0.25 / e ** 2))}")

p = np.array([0.38, 0.33, 0.29])         # A, B, outros/brancos
n = 1500
g = Gerador(2027)
u = g.unif(n)
voto = np.where(u < p[0], 0, np.where(u < p[0] + p[1], 1, 2))
ph = np.bincount(voto, minlength=3) / n
print(f"\nAmostra simulada, n = {n}: A = {ph[0]:.3f},"
      f" B = {ph[1]:.3f},"
      f" outros = {ph[2]:.3f}")
for j, nome in ((0, "A"), (1, "B")):
    m = z * np.sqrt(ph[j] * (1 - ph[j]) / n)
    print(f"  IC 95% para {nome}: [{ph[j] - m:.3f}; {ph[j] + m:.3f}]")
dif = ph[0] - ph[1]
se = np.sqrt((ph[0] + ph[1] - dif ** 2) / n)
print(f"  Diferenca A - B = {dif:.3f}, EP = {se:.4f}")
print(f"  IC 95% da diferenca: [{dif - z * se:.3f};"
      f" {dif + z * se:.3f}]")
vi = (ph[0] * (1 - ph[0]) + ph[1] * (1 - ph[1])) / n
print(f"  EP ingenuo (soma das variancias) = {np.sqrt(vi):.4f}")
