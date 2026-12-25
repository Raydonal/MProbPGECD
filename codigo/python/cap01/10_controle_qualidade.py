"""Cap. 1: Amostragem de aceitação: hipergeométrica e binomial."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from math import comb

N, n, c = 200, 20, 1          # lote, amostra, aceitação: X <= c


def p_aceita_hip(D):
    return sum(comb(D, x) * comb(N - D, n - x)
               for x in range(c + 1)) / comb(N, n)


def p_aceita_bin(D):
    p = D / N
    return sum(comb(n, x) * p ** x * (1 - p) ** (n - x)
               for x in range(c + 1))


print(f"Lote N = {N}, amostra n = {n}, aceita se defeituosos <= {c}")
print("  D  fração  P(aceita) hiperg.  binomial")
for D in [0, 2, 5, 10, 20, 30, 40]:
    print(f"{D:3d} {D / N:7.3f} {p_aceita_hip(D):17.4f}"
          f" {p_aceita_bin(D):9.4f}")
D = 0
while p_aceita_hip(D) > 0.10:
    D += 1
print(f"Menor D com P(aceita) <= 0,10: D = {D}")
