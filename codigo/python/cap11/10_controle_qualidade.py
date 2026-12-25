"""Cap. 11: Gráfico de controle da média: alarmes falsos e poder."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import gamma, norm  # noqa: E402

a0 = 2 * norm.sf(3)
print(f"Limites mu +/- 3 sigma/raiz(n): alarme falso = {a0:.5f}")
print(f"CMS0 = {1 / a0:.1f}")
print("\nDeslocamento delta (em sigma) -> P(sinal) e CMS1")
print("delta    n=1: P    CMS1     n=5: P    CMS1")
for d in (0.5, 1.0, 1.5, 2.0):
    lin = f"{d:5.1f}"
    for n in (1, 5):
        r = np.sqrt(n) * d
        ps = norm.sf(3 - r) + norm.cdf(-3 - r)
        lin += f"   {ps:8.4f}  {1 / ps:6.1f}"
    print(lin)
# Dados exponenciais (assimetricos): media de 5 ~ Gama(5, taxa 5)
print("\nProcesso Exp(1), subgrupos de tamanho n, limites normais:")
for n in (5, 20, 100):
    ls, li = 1 + 3 / np.sqrt(n), 1 - 3 / np.sqrt(n)
    acima = gamma.sf(ls, n, scale=1 / n)
    abaixo = gamma.cdf(li, n, scale=1 / n) if li > 0 else 0.0
    print(f"  n = {n:3d}: P(acima) = {acima:.5f},"
          f" P(abaixo) = {abaixo:.5f},"
          f" CMS0 = {1 / (acima + abaixo):.0f}")
