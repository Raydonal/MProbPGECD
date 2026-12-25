"""Cap. 10: Quantos lançamentos? Chebyshev, Hoeffding e TCL."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

from scipy.stats import binom, norm  # noqa: E402

eps, delta = 0.05, 0.01
n_cheb = int(np.ceil(1 / (4 * eps**2 * delta)))
n_hoef = int(np.ceil(np.log(2 / delta) / (2 * eps**2)))
n_tcl = int(np.ceil(norm.ppf(1 - delta / 2)**2 / (4 * eps**2)))
print(f"eps = {eps}, delta = {delta}")
print(f"Chebyshev: n >= {n_cheb}")
print(f"Hoeffding: n >= {n_hoef}")
print(f"TCL (aprox.): n >= {n_tcl}")

print("\nP(|S_n/n - 1/2| >= eps) exata (binomial, p = 1/2)")
for n in [n_tcl, n_hoef, n_cheb]:
    k = np.arange(n + 1)
    fora = np.abs(k - n / 2) >= n * eps - 1e-9
    print(f"n = {n:5d}: {np.sum(binom.pmf(k[fora], n, 0.5)):.2e}")
