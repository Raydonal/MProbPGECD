"""Cap. 2: Probabilidade geométrica: o problema do encontro."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Dois caminhões chegam a uma doca em instantes X, Y ~ U(0, 60) min,
# independentes; cada um espera w minutos pelo outro.
g = Gerador(2027)
M = 10000
x = 60 * g.unif(M)
y = 60 * g.unif(M)
print("  w  simulação  teoria 1-(1-w/60)^2")
for w in [5, 10, 15, 20, 30]:
    sim = np.mean(np.abs(x - y) <= w)
    teo = 1 - (1 - w / 60) ** 2
    print(f"{w:3d} {sim:10.4f} {teo:10.4f}")
# Que espera garante 90% de chance de encontro?
w90 = 60 * (1 - np.sqrt(0.1))
print(f"espera para P = 0,90: w = {w90:.2f} min")
