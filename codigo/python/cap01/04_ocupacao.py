"""Cap. 1: Bolas e urnas: estatísticas MB, BE e FD."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from itertools import (combinations, combinations_with_replacement,
                       product)
from math import comb

n, k = 2, 3                 # 2 partículas, 3 estados
mb = list(product(range(k), repeat=n))
be = list(combinations_with_replacement(range(k), n))
fd = list(combinations(range(k), n))
print("Configurações de 2 partículas em 3 estados")
for nome, conf in [("MB", mb), ("BE", be), ("FD", fd)]:
    mesma = sum(len(set(c)) < n for c in conf)
    print(f"{nome}: {len(conf)} configurações; "
          f"P(mesmo estado) = {mesma}/{len(conf)}")


def p_cela(j, n, k, est):
    """P(uma cela fixada recebe exatamente j bolas)."""
    if est == "MB":
        return comb(n, j) * (k - 1) ** (n - j) / k ** n
    if est == "BE":
        return comb(n - j + k - 2, n - j) / comb(n + k - 1, n)
    return {0: 1 - n / k, 1: n / k}.get(j, 0.0)


n, k = 10, 20
print(f"\nn = {n} bolas, k = {k} celas: P(cela 1 tem j bolas)")
print(" j      MB      BE      FD")
for j in range(5):
    lin = [p_cela(j, n, k, s) for s in ("MB", "BE", "FD")]
    print(f"{j:2d}" + "".join(f"{v:8.4f}" for v in lin))
