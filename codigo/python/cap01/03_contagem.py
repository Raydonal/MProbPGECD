"""Cap. 1: Os quatro esquemas de amostragem e outras contagens."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from itertools import (combinations, combinations_with_replacement,
                       permutations, product)
from math import comb, e, factorial, perm, pi, sqrt


def quatro(n, k):
    return (n ** k, perm(n, k), comb(n, k), comb(n + k - 1, k))


print("Amostras de tamanho k de n objetos")
print("  n  k  ord.c/rep  ord.s/rep  n-ord.s/rep  n-ord.c/rep")
for n, k in [(4, 2), (10, 3), (60, 6)]:
    a, b, c, d = quatro(n, k)
    print(f"{n:3d}{k:3d} {a:10d} {b:10d} {c:12d} {d:12d}")

# Conferência por força bruta (n = 4, k = 2)
U = range(4)
bruta = (len(list(product(U, repeat=2))),
         len(list(permutations(U, 2))),
         len(list(combinations(U, 2))),
         len(list(combinations_with_replacement(U, 2))))
print("Força bruta (4, 2):", *bruta)

print(f"\nMega-Sena  C(60,6)  = {comb(60, 6)}")
print(f"Lotofácil  C(25,15) = {comb(25, 15)}")
ana = factorial(13) // factorial(2) ** 4
print(f"Anagramas de PROBABILIDADE = 13!/(2!)^4 = {ana}")

print("\nStirling: n! ~ sqrt(2 pi n) (n/e)^n")
for n in [5, 10, 20]:
    st = sqrt(2 * pi * n) * (n / e) ** n
    print(f"n = {n:2d}  razão n!/Stirling = {factorial(n) / st:.5f}")
