"""Cap. 1: O paradoxo de Bertrand: três cordas 'ao acaso'."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
R = 10000
lado = np.sqrt(3)                  # lado do triângulo inscrito
# A: dois pontos uniformes na circunferência
t = 2 * np.pi * g.unif(2 * R).reshape(R, 2)
cA = 2 * np.abs(np.sin((t[:, 0] - t[:, 1]) / 2))
# B: raio aleatório, ponto uniforme sobre o raio
d = g.unif(R)
cB = 2 * np.sqrt(1 - d ** 2)
# C: ponto médio uniforme no disco (distância ao centro = sqrt(U))
r = np.sqrt(g.unif(R))
cC = 2 * np.sqrt(1 - r ** 2)
print("P(corda > lado do triângulo)  simulação  teoria")
casos = [("A extremos", cA, "1/3"), ("B raio", cB, "1/2"),
         ("C ponto médio", cC, "1/4")]
for nome, c, teo in casos:
    print(f"{nome:15s} {np.mean(c > lado):22.4f} {teo:>7s}")
