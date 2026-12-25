"""Cap. 11: SGD e a média de Polyak-Ruppert."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# perda (theta - x)^2 / 2, dados Exp(1): theta* = 1, sigma^2 = 1
g = Gerador(2027)
n, R, z = 1000, 2000, 1.959964
x = -np.log(g.unif(R * n)).reshape(R, n)
theta = np.zeros(R)
soma = np.zeros(R)
for k in range(1, n + 1):
    passo = 0.5 * k ** (-0.6)
    theta = theta - passo * (theta - x[:, k - 1])
    soma += theta
media = soma / n
print(f"SGD com passo 0.5 k^(-0.6), n = {n}, {R} replicas")
print(f"n*Var(ultimo iterado)       = {n * theta.var(ddof=1):8.3f}")
print(f"n*Var(media dos iterados)   = {n * media.var(ddof=1):8.3f}")
print(f"n*Var(media amostral)       = "
      f"{n * x.mean(axis=1).var(ddof=1):8.3f}")
print("Limite teorico (Polyak-Ruppert): sigma^2 = 1")
cob = np.abs(media - 1) <= z / np.sqrt(n)
print(f"Cobertura de media +/- 1,96/raiz(n): {cob.mean():.3f}")
