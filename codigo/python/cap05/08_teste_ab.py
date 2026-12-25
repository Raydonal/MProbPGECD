"""Cap. 5: Teste A/B com a distribuição beta."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.special import betaln, gammaln  # noqa: E402
from scipy.stats import beta  # noqa: E402

nA, sA, nB, sB = 1000, 120, 1000, 145     # visitantes e conversões
aA, bA = 1 + sA, 1 + nA - sA              # priori Beta(1, 1)
aB, bB = 1 + sB, 1 + nB - sB
for nome, a, b in [("A", aA, bA), ("B", aB, bB)]:
    print(f"{nome}: posteriori Beta({a}, {b}), "
          f"media {a / (a + b):.4f}, "
          f"IC 95% [{beta.ppf(0.025, a, b):.4f}; "
          f"{beta.ppf(0.975, a, b):.4f}]")

# P(pB > pA) = integral de f_B(x) F_A(x) dx (regra do trapézio)
x = np.linspace(0, 1, 20001)
h = beta.pdf(x, aB, bB) * beta.cdf(x, aA, bA)
prob = (h.sum() - 0.5 * (h[0] + h[-1])) * (x[1] - x[0])
print(f"\nP(pB > pA | dados) = {prob:.4f}")

# Preditiva: conversões entre os próximos m = 200 visitantes de B
m = 200
k = np.arange(m + 1)
lc = gammaln(m + 1) - gammaln(k + 1) - gammaln(m - k + 1)
bb = np.exp(lc + betaln(k + aB, m - k + bB) - betaln(aB, bB))
ph = sB / nB
bi = np.exp(lc + k * np.log(ph) + (m - k) * np.log(1 - ph))
for nome, f in [("beta-binomial", bb), ("binomial (p fixo)", bi)]:
    mu = (k * f).sum()
    dp = np.sqrt(((k - mu)**2 * f).sum())
    print(f"{nome:18s} media {mu:6.2f}  dp {dp:5.2f}  "
          f"P(K >= 40) = {f[40:].sum():.4f}")
