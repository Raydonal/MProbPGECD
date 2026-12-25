"""Cap. 3: Confiabilidade de sistemas em série, paralelo e ponte."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

p = 0.9
print(f"Confiabilidade de cada componente: p = {p}")
for n in (2, 5, 10):
    print(f"n = {n:2d}: série = {p**n:.4f}, paralelo = "
          f"{1 - (1 - p)**n:.6f}")

# Sistema da figura: (1 em paralelo com 2) em série com 3
r_sis = (1 - (1 - p) ** 2) * p
print(f"\n(1 || 2) -- 3: R = {r_sis:.4f}")

# Ponte: condicionar no componente central 5
r_com5 = (1 - (1 - p) ** 2) ** 2       # 5 funciona
r_sem5 = 1 - (1 - p ** 2) ** 2          # 5 falha
r_ponte = p * r_com5 + (1 - p) * r_sem5
print(f"Ponte: R(5 ok) = {r_com5:.4f}, R(5 falha) = {r_sem5:.4f}")
print(f"Ponte: R = {r_ponte:.5f}")

# Monte Carlo da ponte com o gerador portátil
g = Gerador(2027)
R = 50000
x = g.unif(5 * R).reshape(R, 5) < p
c1, c2, c3, c4, c5 = x.T
# caminhos mínimos: 1-4, 2-3, 1-5-3, 2-5-4
ok = (c1 & c4) | (c2 & c3) | (c1 & c5 & c3) | (c2 & c5 & c4)
print(f"Monte Carlo ({R} réplicas): R = {ok.mean():.5f}")
