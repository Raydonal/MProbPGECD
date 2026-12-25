"""Cap. 2: O jogo do ladrilho (franc-carreau) de Buffon."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Moeda de raio r cai num piso de ladrilhos quadrados de lado l;
# o jogador ganha se a moeda não toca nenhuma junta.
l, r = 30.0, 5.0
g = Gerador(2027)
M = 10000
cx = l * g.unif(M)                 # centro uniforme no ladrilho
cy = l * g.unif(M)
dentro = (cx > r) & (cx < l - r) & (cy > r) & (cy < l - r)
print(f"l = {l:.0f} cm, r = {r:.0f} cm")
print(f"simulação: {dentro.mean():.4f}")
print(f"teoria (l-2r)^2/l^2 = {(l - 2 * r) ** 2 / l ** 2:.4f}")
# diâmetro que dá ao jogador 60% de chance
d60 = l * (1 - np.sqrt(0.6))
print(f"diâmetro para P = 0,60: d = {d60:.3f} cm")
