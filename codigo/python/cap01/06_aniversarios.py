"""Cap. 1: Aniversários e colisões de funções de hash."""
import sys
from math import exp, log, log1p, sqrt
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def p_col(n, N=365):
    """P(ao menos uma coincidência entre n sorteios em N valores)."""
    s = sum(log1p(-i / N) for i in range(n))
    return 1 - exp(s)


print("  n   exata   aprox. 1-exp(-n(n-1)/(2N))")
for n in [10, 20, 23, 30, 40, 50, 57, 70]:
    ap = 1 - exp(-n * (n - 1) / 730)
    print(f"{n:3d} {p_col(n):7.4f} {ap:9.4f}")


def menor_n(alvo, N):
    s, n = 0.0, 0
    while 1 - exp(s) < alvo:
        s += log1p(-n / N)
        n += 1
    return n


print(f"Menor n com P >= 0,5:  {menor_n(0.5, 365)}")
print(f"Menor n com P >= 0,99: {menor_n(0.99, 365)}")

g = Gerador(2027)
R, n = 20000, 23
dias = np.floor(365 * g.unif(R * n)).reshape(R, n)
col = np.mean([len(set(d)) < n for d in dias])
print(f"Simulação ({R} grupos de 23): {col:.4f}")

print("\nHash de b bits: n para P(colisão) = 1/2")
N = 2.0 ** 32
print(f"b = 32 exato: {menor_n(0.5, N)}")
for b in [32, 64, 128]:
    n50 = sqrt(2 * log(2) * 2.0 ** b)
    print(f"b = {b:3d} aprox.: {n50:.4g}")
p = 1e-9
n_uuid = sqrt(2 * 2.0 ** 122 * p)
print(f"UUID v4 (122 bits), n para P = 1e-9: {n_uuid:.3g}")
