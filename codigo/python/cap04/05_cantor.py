"""Cap. 4: A variável de Cantor: contínua, mas sem densidade."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

n, m = 20000, 30                    # amostras, dígitos ternários
g = Gerador(2027)
b = (g.unif(n * m).reshape(n, m) < 0.5).astype(float)
pot = np.arange(1, m + 1)
x = (2 * b / 3.0 ** pot).sum(axis=1)   # X = sum 2 B_i / 3^i
v = (b / 2.0 ** pot).sum(axis=1)       # F(X) = sum B_i / 2^i
print(f"P(X <= 1/4)        = {np.mean(x <= 0.25):.4f} (teórica 1/3)")
print(f"P(X <= 0.1)        = {np.mean(x <= 0.1):.4f} (teórica 1/5)")
print(f"P(1/3 < X < 2/3)   = {np.mean((x > 1/3) & (x < 2/3)):.4f}"
      " (teórica 0)")
print(f"Média de X         = {x.mean():.4f} (teórica 1/2)")
print(f"Variância de X     = {x.var():.4f} (teórica 1/8)")
print(f"Média de F(X)      = {v.mean():.4f} (uniforme: 1/2)")
print(f"Variância de F(X)  = {v.var():.4f} (uniforme: 0.0833)")
# Quantos pontos distintos caem em cada um dos 3^6 = 729 intervalos?
caixas = np.unique(np.floor(x * 3 ** 6).astype(int))
print(f"Intervalos de tamanho 3^-6 visitados: {caixas.size}"
      " de 729 (2^6 = 64 possíveis)")
