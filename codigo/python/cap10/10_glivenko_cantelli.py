"""Cap. 10: Glivenko-Cantelli: distância de Kolmogorov D_n."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
x = -np.log(g.unif(10000))     # Exp(1)
print("       n      D_n  sqrt(n) D_n   faixa DKW 95%")
for n in [10, 100, 1000, 10000]:
    xs = np.sort(x[:n])
    F = 1 - np.exp(-xs)
    i = np.arange(1, n + 1)
    D = max(np.max(i / n - F), np.max(F - (i - 1) / n))
    dkw = np.sqrt(np.log(2 / 0.05) / (2 * n))
    print(f"{n:8d} {D:8.4f} {np.sqrt(n) * D:12.4f} {dkw:15.4f}")

# Tamanho de amostra para a faixa DKW: 2 exp(-2 n eps^2) <= delta
print("\nn mínimo para a faixa DKW (delta = 0,05):")
for eps in [0.1, 0.05, 0.01]:
    n = int(np.ceil(np.log(2 / 0.05) / (2 * eps**2)))
    print(f"eps = {eps:.2f}: n = {n:6d}")
k = 100
n = int(np.ceil(np.log(2 * k / 0.05) / (2 * 0.05**2)))
print(f"cota da união em k = {k} pontos, eps = 0.05: n = {n}")
