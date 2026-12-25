"""Cap. 8: Dados, polinômios e os dados de Sicherman."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def fgp(faces):
    """Coeficientes da FGP (vezes 6) de um dado com essas faces."""
    c = np.zeros(max(faces) + 1)
    for f in faces:
        c[f] += 1
    return c


comum = fgp([1, 2, 3, 4, 5, 6])
d1 = fgp([1, 2, 2, 3, 3, 4])
d2 = fgp([1, 3, 4, 5, 6, 8])
soma_c = np.convolve(comum, comum)     # produto de polinômios
soma_s = np.convolve(d1, d2)
print("Soma de dois dados: 36 x P(S = k)")
print("  k  comuns  Sicherman")
for k in range(2, 13):
    print(f"{k:3d} {soma_c[k]:7.0f} {soma_s[k]:10.0f}")
print("Distribuições idênticas:", bool(np.all(soma_c == soma_s)))

tres = np.convolve(soma_c, comum)
print(f"Três dados: P(S = 10) = {tres[10]:.0f}/216"
      f" = {tres[10] / 216:.4f}")

# Simulação dos dados de Sicherman com o gerador portátil
g = Gerador(2027)
R = 20000
f1 = np.array([1, 2, 2, 3, 3, 4])
f2 = np.array([1, 3, 4, 5, 6, 8])
i1 = np.floor(6 * g.unif(R)).astype(int)
i2 = np.floor(6 * g.unif(R)).astype(int)
s = f1[i1] + f2[i2]
print(f"\nSimulação ({R} lances do par de Sicherman)")
print(f"freq(S = 7)  = {np.mean(s == 7):.4f}  (exato {6 / 36:.4f})")
print(f"freq(S = 12) = {np.mean(s == 12):.4f}  (exato {1 / 36:.4f})")
print(f"média de S   = {np.mean(s):.4f}  (exato 7)")
