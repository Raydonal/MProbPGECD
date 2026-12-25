"""Cap. 2: Falhas raras e Borel-Cantelli: o sistema estabiliza?"""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Após cada correção, a chance de incidente grave no dia k cai como
# p_k = c / k^2 (modelo A) ou c / k (modelo B), com c = 0,5.
c, H = 0.5, 1000
k = np.arange(1, H + 1)
pA, pB = c / k ** 2, c / k
# cota de Boole para P(algum incidente depois do dia m), modelo A
# cauda[m] = soma_{k > m} p_k da série INFINITA (c*pi^2/6 menos a soma parcial)
cauda = c * np.pi ** 2 / 6 - np.concatenate(([0.0], np.cumsum(pA)))
m = int(np.argmax(cauda <= 0.01))          # dias 1..m ficam de fora
print(f"soma infinita c*pi^2/6 = {c * np.pi ** 2 / 6:.4f}")
print(f"menor m com soma_(k>m) p_k <= 0,01: m = {m}")
print(f"  (cota exata usada: {cauda[m]:.5f})")
g = Gerador(2027)
M = 1000
for nome, p in [("A: c/k^2", pA), ("B: c/k", pB)]:
    N = np.zeros(M)
    tarde = np.zeros(M, dtype=bool)
    for j in range(M):
        x = g.unif(H) < p
        N[j] = x.sum()
        tarde[j] = x[m:].any()
    print(f"modelo {nome}")
    print(f"  média de incidentes em {H} dias = {N.mean():.3f}")
    print(f"  freq(incidente após o dia {m})  = {tarde.mean():.3f}")
