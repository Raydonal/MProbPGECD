"""Cap. 10: A máquina de escrever e a massa que escapa."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
u = g.unif(5)
print("Máquina de escrever: Y_n = 1{U em I_n}, n = 2^m + i")
print("Índices n (m = 6, ..., 10) com Y_n(omega) = 1:")
for j, w in enumerate(u, 1):
    picos = [2**m + int(np.floor(w * 2**m)) for m in range(6, 11)]
    txt = " ".join(f"{p:5d}" for p in picos)
    print(f"omega {j}: U = {w:.4f}  picos: {txt}")
print("P(Y_n = 1) no bloco m: 2^-m; m = 10 -> "
      f"{2.0**-10:.5f}")

print("\nMassa que escapa: Z_n = n 1{U < 1/n}, E Z_n = 1")
print("omega       U   último n com Z_n > 0")
for j, w in enumerate(u, 1):
    ult = int(np.ceil(1 / w)) - 1
    print(f"{j:5d} {w:7.4f} {ult:22d}")
