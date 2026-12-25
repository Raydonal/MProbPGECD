"""Cap. 1: O problema do Cavaleiro de Méré."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

p1 = 1 - (5 / 6) ** 4
p2 = 1 - (35 / 36) ** 24
print(f"P(ao menos um 6 em 4 lances)        = {p1:.4f}")
print(f"P(ao menos um duplo 6 em 24 lances) = {p2:.4f}")
n = 1
while 1 - (35 / 36) ** n < 0.5:
    n += 1
print(f"Menor n com P(duplo 6) >= 1/2: n = {n}")

# Simulação com o gerador portátil
g = Gerador(2027)
R = 20000
d1 = np.floor(6 * g.unif(4 * R)).reshape(R, 4) + 1
v1 = np.mean((d1 == 6).any(axis=1))
d2 = np.floor(6 * g.unif(48 * R)).reshape(R, 24, 2) + 1
v2 = np.mean(((d2[:, :, 0] == 6) & (d2[:, :, 1] == 6)).any(axis=1))
print(f"\nSimulação com {R} rodadas de cada jogo")
print(f"Jogo 1 (um 6 em 4 lances):       {v1:.4f}")
print(f"Jogo 2 (duplo 6 em 24 lances):   {v2:.4f}")
