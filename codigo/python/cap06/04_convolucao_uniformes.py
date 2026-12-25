"""Cap. 6: Somas de uniformes e a convolução (Irwin-Hall)."""
import sys
from math import comb, factorial, floor
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import norm  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def fda_ih(x, n):
    """Fda de U1 + ... + Un (Irwin-Hall), fórmula exata."""
    if x <= 0:
        return 0.0
    if x >= n:
        return 1.0
    s = sum((-1) ** k * comb(n, k) * (x - k) ** n
            for k in range(floor(x) + 1))
    return s / factorial(n)


print("Fda exata de S_n = U1 + ... + Un")
print(f"  P(S_2 <= 1,5)  = {fda_ih(1.5, 2):.4f}")
print(f"  P(S_3 <= 1)    = {fda_ih(1, 3):.4f}   (1/6)")
print(f"  P(S_3 <= 2)    = {fda_ih(2, 3):.4f}   (5/6)")

g = Gerador(2027)
R = 100000
s3 = g.unif(3 * R).reshape(R, 3).sum(axis=1)
print(f"\nSimulação ({R} réplicas): "
      f"P(S_3 <= 1) = {np.mean(s3 <= 1):.4f}")

print("\nS_12 - 6 como aproximação de N(0,1)")
print("     z   P(S12-6 <= z)   Phi(z)")
for z in (0.5, 1.0, 2.0, 3.0):
    print(f"  {z:4.1f}   {fda_ih(z + 6, 12):.6f}    "
          f"{norm.cdf(z):.6f}")
cauda = 1 - fda_ih(10, 12)
print(f"  P(S12 - 6 > 4) = {cauda:.2e}  vs  normal {norm.sf(4):.2e}")
