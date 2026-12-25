"""Cap. 8: Convergência de funções características da binomial."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402

p = 0.3
t = np.linspace(0, 3, 601)
print("Bin(n; 0,3) padronizada contra N(0,1), |t| <= 3")
print("     n   sup|phi_n - phi|   raiz(n) x sup")
for n in [10, 30, 100, 300, 1000, 3000]:
    sd = np.sqrt(n * p * (1 - p))
    fc = (np.exp(-1j * t * n * p / sd)
          * (1 - p + p * np.exp(1j * t / sd)) ** n)
    e = np.max(np.abs(fc - np.exp(-t ** 2 / 2)))
    print(f"{n:6d} {e:18.5f} {np.sqrt(n) * e:15.4f}")

lam = 2.0
t = np.linspace(0, np.pi, 1001)
print("\nBin(n; 2/n) contra Poisson(2), |t| <= pi")
print("     n   sup|phi_n - phi|   n x sup")
for n in [10, 100, 1000, 10000]:
    fb = (1 - lam / n + lam / n * np.exp(1j * t)) ** n
    fp = np.exp(lam * (np.exp(1j * t) - 1))
    e = np.max(np.abs(fb - fp))
    print(f"{n:6d} {e:18.5f} {n * e:9.4f}")
