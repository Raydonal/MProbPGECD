"""Cap. 5: Amostragem de Thompson com prioris beta."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import beta  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

p = np.array([0.10, 0.12, 0.15])     # taxas verdadeiras (ocultas)
K, T = len(p), 3000
g = Gerador(2027)
a, b = np.ones(K), np.ones(K)        # prioris Beta(1, 1)
puxadas = np.zeros(K, dtype=int)
regret, conv = 0.0, 0
for t in range(T):
    u = g.unif(K + 1)
    theta = beta.ppf(u[:K], a, b)    # um sorteio de cada posteriori
    j = int(np.argmax(theta))
    y = int(u[K] < p[j])             # o visitante compra?
    a[j] += y
    b[j] += 1 - y
    puxadas[j] += 1
    conv += y
    regret += p.max() - p[j]
    if t + 1 in (300, 1000, 3000):
        print(f"t = {t + 1:4d}: puxadas = {puxadas.tolist()}, "
              f"arrependimento = {regret:6.2f}")

print(f"\nconversoes (Thompson): {conv}")
print("media a posteriori: "
      + ", ".join(f"{x:.4f}" for x in a / (a + b)))
eq = T * p.max() - T / K * p.sum()
print(f"arrependimento da divisao igual: {eq:.2f}")
# P(braço 3 é o melhor | dados), por integração numérica
x = np.linspace(0, 1, 20001)
h = (beta.pdf(x, a[2], b[2]) * beta.cdf(x, a[0], b[0])
     * beta.cdf(x, a[1], b[1]))
pm = (h.sum() - 0.5 * (h[0] + h[-1])) * (x[1] - x[0])
print(f"P(versao 3 e a melhor | dados) = {pm:.4f}")
