"""Cap. 8: Atributos aleatórios de Fourier para o núcleo gaussiano."""
import sys
from math import ceil, log
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

x = np.array([0.3, -0.2])
y = x + np.array([0.6, 0.8])  # |x - y| = 1, sigma = 1
k = np.exp(-np.sum((x - y) ** 2) / 2)
vf = 1 + k ** 4 / 2 - k ** 2     # variância de um atributo com fase
vcs = (1 + k ** 4) / 2 - k ** 2  # variância de um par (cos, sen)
print(f"k(x, y) = {k:.5f}")
print(f"Var por atributo: fase {vf:.4f}; par cos-sen {vcs:.4f}")
g = Gerador(2027)
R = 500
print("  D   média(fase)  dp(fase) [teoria]   dp(cos-sen) [teoria]")
for D in (10, 100, 1000):
    kf = np.zeros(R)
    kc = np.zeros(R)
    for r in range(R):
        W = g.matriz_normal(D, 2)
        b = 2 * np.pi * g.unif(D)
        kf[r] = np.mean(2 * np.cos(W @ x + b) * np.cos(W @ y + b))
        W2 = g.matriz_normal(D // 2, 2)
        kc[r] = np.mean(np.cos(W2 @ (x - y)))
    print(f"{D:5d} {kf.mean():10.4f} {kf.std(ddof=1):9.4f}"
          f" [{np.sqrt(vf / D):.4f}] {kc.std(ddof=1):11.4f}"
          f" [{np.sqrt(2 * vcs / D):.4f}]")
eps, dl, n = 0.05, 0.05, 1000
print(f"Hoeffding, erro < {eps:.2f} em todos os pares de {n} pontos")
print(f"  com prob. >= {1 - dl:.2f}: D >="
      f" {ceil(8 * log(2 * n ** 2 / dl) / eps ** 2)}")
