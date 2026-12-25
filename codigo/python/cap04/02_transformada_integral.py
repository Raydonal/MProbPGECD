"""Cap. 4: A transformada integral de probabilidade."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import norm  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

n = 10000
g = Gerador(2027)
x = np.abs(g.normal(n))             # X = |Z|, F(x) = 2*Phi(x) - 1
v = 2 * norm.cdf(x) - 1             # V = F(X)
cont = np.bincount(np.minimum((10 * v).astype(int), 9),
                   minlength=10)
print("Caso contínuo: X = |Z|, V = F(X) = 2 Phi(X) - 1")
print("Contagens de V nos decis (esperado 1000 cada):")
print(" ", " ".join(str(c) for c in cont))
qui = np.sum((cont - n / 10) ** 2 / (n / 10))
print(f"Estatística qui-quadrado (9 g.l.) = {qui:.2f}")
print(f"Média de V = {v.mean():.4f} (1/2);"
      f" variância = {v.var():.4f} (1/12 = 0.0833)")

# Caso discreto: X = número de seis em 3 lances de um dado
d = np.floor(6 * g.unif(3 * n)).reshape(n, 3) + 1
xs = (d == 6).sum(axis=1)
pmf = np.array([125, 75, 15, 1]) / 216
F = np.cumsum(pmf)
vd = F[xs]
print("\nCaso discreto: X = número de seis em 3 lances")
print("Valores possíveis de F(X):", np.round(F, 4))
for a in F:
    print(f"  P(F(X) <= {a:.4f}) = {np.mean(vd <= a + 1e-12):.4f}")
print(f"P(F(X) <= 0.5) = {np.mean(vd <= 0.5):.4f} (uniforme: 0.5)")
