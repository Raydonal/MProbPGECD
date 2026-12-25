"""Cap. 4: Normal padrão por aceitação e rejeição, proposta de
Laplace."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import math  # noqa: E402
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

c = math.sqrt(2 * math.e / math.pi)
print(f"Constante c = sqrt(2e/pi) = {c:.4f};  1/c = {1 / c:.4f}")
m = 20000                           # número de propostas
g = Gerador(2027)
u = g.unif(3 * m).reshape(m, 3)
y = -np.log(u[:, 0])                # |Y| ~ Exp(1)
y = np.where(u[:, 1] < 0.5, -y, y)  # sinal aleatório: Y ~ Laplace
razao = np.exp(-0.5 * (np.abs(y) - 1) ** 2)   # f(y) / (c g(y))
aceita = u[:, 2] <= razao
x = y[aceita]
print(f"Propostas = {m}, aceitas = {x.size}")
print(f"Taxa de aceitação = {x.size / m:.4f}")
print(f"Média = {x.mean():.4f}, variância = {x.var(ddof=1):.4f}")
print(f"P(|X| <= 1.96) estimada = {np.mean(np.abs(x) <= 1.96):.4f}"
      " (teórica 0.9500)")
