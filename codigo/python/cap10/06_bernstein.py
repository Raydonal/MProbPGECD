"""Cap. 10: Weierstrass via LGN: polinômios de Bernstein."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

from scipy.stats import binom  # noqa: E402

x = np.arange(1001) / 1000
fs = {"|x - 1/2|": lambda t: np.abs(t - 0.5),
      "sen(2 pi x)": lambda t: np.sin(2 * np.pi * t)}
print("Erro uniforme sup |B_n f - f| na grade de 1001 pontos")
print("     n   f = |x-1/2|   sqrt(n) erro   f = sen(2 pi x)")
for n in [10, 100, 1000, 10000]:
    k = np.arange(n + 1)
    P = binom.pmf(k[None, :], n, x[:, None])
    err = []
    for f in fs.values():
        B = P @ f(k / n)
        err.append(np.max(np.abs(B - f(x))))
    print(f"{n:6d} {err[0]:13.5f} {np.sqrt(n) * err[0]:14.4f}"
          f" {err[1]:17.5f}")
print(f"limite de sqrt(n) erro em x = 1/2: "
      f"1/sqrt(2 pi) = {1 / np.sqrt(2 * np.pi):.4f}")
