"""Cap. 7: Markov, Cantelli, Chernoff e Hoeffding contra a cauda."""
import sys
from math import exp, log
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from scipy.stats import binom  # noqa: E402

# X ~ Bin(100, 1/2): cotas para P(X >= a)
n, p = 100, 0.5
mu, var = n * p, n * p * (1 - p)
print("P(X >= a), X ~ Bin(100, 1/2)")
print("  a     exata    Markov  Cantelli  Chernoff Hoeffding")
for a in [55, 60, 70, 80, 90]:
    exata = binom.sf(a - 1, n, p)
    markov = mu / a
    cheb = var / (var + (a - mu) ** 2)        # Cantelli (unilateral)
    x = a / n
    kl = x * log(x / p) + (1 - x) * log((1 - x) / (1 - p))
    chern = exp(-n * kl)
    hoef = exp(-2 * (a - mu) ** 2 / n)
    print(f"{a:3d} {exata:9.2e} {markov:9.2e} {cheb:9.2e}"
          f" {chern:9.2e} {hoef:9.2e}")

# Eventos raros: Bernoulli(0,01), n = 10000, P(média >= p + eps)
n, p, eps = 10000, 0.01, 0.005
t = n * eps
exata = binom.sf(n * (p + eps) - 1, n, p)
hoef = exp(-2 * n * eps ** 2)
bern = exp(-t ** 2 / (2 * (n * p * (1 - p) + t / 3)))
print("\nBer(0,01), n = 10000: P(média >= 0,015)")
print(f"exata {exata:.2e}; Hoeffding {hoef:.3f}; "
      f"Bernstein {bern:.2e}")
