"""Cap. 10: Lei dos grandes números com moedas: a média e a soma."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
x = (g.unif(100000) < 0.5).astype(int)    # 1 = cara
S = np.cumsum(x)
n = np.arange(1, len(x) + 1)

print("       n      S_n   S_n/n   S_n - n/2")
for k in [10, 100, 1000, 10000, 100000]:
    s = int(S[k - 1])
    print(f"{k:8d} {s:8d} {s / k:7.4f} {s - k / 2:+11.1f}")

# A lente do omega: ultima visita ao conjunto ruim |S_n/n - 1/2| > eps
print("\nÚltimo n (até 100000) com |S_n/n - 1/2| > eps")
for eps in [0.1, 0.05, 0.02, 0.01]:
    ruim = np.abs(S / n - 0.5) > eps
    print(f"eps = {eps:4.2f}:  último n = {int(n[ruim].max()):6d}")

# Empates (S_n = n/2) e maior |S_n - n/2|
emp = int(np.sum(2 * S == n))
print(f"\nEmpates S_n = n/2 até 100000: {emp}")
print(f"max |S_n - n/2| até 100000: {np.max(np.abs(S - n / 2)):.1f}")
