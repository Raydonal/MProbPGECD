"""Cap. 2: A agulha de Buffon: estimando pi jogando agulhas."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import math  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Assoalho com retas paralelas a distância d = 1; agulha L = 1.
# y = distância do centro à reta mais próxima ~ U(0, 1/2)
# Versão 1: ângulo theta ~ U(0, pi/2) (usa pi para estimar pi!)
g = Gerador(2027)
n = 10000
cruz = 0
marcas = {100: None, 1000: None, 10000: None}
for i in range(1, n + 1):
    y, t = g.unif(2)
    if y / 2 <= 0.5 * math.sin(t * math.pi / 2):
        cruz += 1
    if i in marcas:
        marcas[i] = cruz
print("Versão 1 (ângulo uniforme)")
print("     n  cruzamentos  2n/C")
for m, c in marcas.items():
    print(f"{m:6d} {c:12d} {2 * m / c:7.4f}")

# Versão 2: direção por rejeição no quarto de disco (sem usar pi)
g = Gerador(2027)
cruz, usados = 0, 0
for i in range(1, n + 1):
    y = g.unif(1)[0] / 2
    while True:
        v, w = g.unif(2)
        usados += 1
        r2 = v * v + w * w
        if 0 < r2 <= 1:
            break
    seno = w / math.sqrt(r2)
    if y <= 0.5 * seno:
        cruz += 1
print("\nVersão 2 (rejeição, sem pi)")
print(f"n = {n}, cruzamentos = {cruz}, 2n/C = {2 * n / cruz:.4f}")
print(f"taxa de aceitação = {n / usados:.4f}  (teoria pi/4 = 0.7854)")
p = cruz / n
ep = 2 / p ** 2 * math.sqrt(p * (1 - p) / n)
print(f"erro-padrão aproximado de 2n/C = {ep:.4f}")

# Lazzarini (1901): L = 2,5 cm, d = 3 cm, n = 3408, C = 1808
est = 2 * 2.5 * 3408 / (3 * 1808)
print(f"\nLazzarini: 2Ln/(dC) = {est:.7f};  "
      f"355/113 = {355 / 113:.7f}")
