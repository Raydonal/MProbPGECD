"""Cap. 7: E(1/X) não é 1/E(X): a viagem de velocidade incerta."""
import sys
from math import log
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Viagem de d = 100 km com velocidade V ~ U(60, 120) km/h
d, a, b = 100, 60, 120
ev = (a + b) / 2
et = d * log(b / a) / (b - a)               # E(d/V) exato, em horas
print(f"E(V) = {ev:.0f} km/h; d/E(V) = {60 * d / ev:.2f} min")
print(f"E(d/V) exato    = {60 * et:.2f} min")
g = Gerador(2027)
v = a + (b - a) * g.unif(100000)
print(f"E(d/V) simulado = {60 * np.mean(d / v):.2f} min")

# Velocidade média "verdadeira" de várias viagens: média harmônica
vh = 1 / np.mean(1 / v)
print(f"Média aritmética das velocidades: {np.mean(v):.2f} km/h")
print(f"Média harmônica das velocidades:  {vh:.2f} km/h")

# Outra face de Jensen: E(X^2) >= (E X)^2 e E log X <= log E X
print(f"E(V^2) - (E V)^2 = {np.mean(v ** 2) - np.mean(v) ** 2:.1f}")
print(f"E log V = {np.mean(np.log(v)):.4f} <= "
      f"log E V = {log(np.mean(v)):.4f}")
