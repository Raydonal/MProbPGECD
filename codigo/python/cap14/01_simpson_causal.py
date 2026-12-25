"""Cap. 14: Simpson causal: uma tabela, dois grafos, dois efeitos."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Cálculo renal (Cap. 3): Z = 0 se cálculo pequeno; T = A ou B
nA = np.array([87, 263]); sA = np.array([81, 192])
nB = np.array([270, 80]); sB = np.array([234, 55])
pA = sA / nA; pB = sB / nB             # P(Y = 1 | T, Z)
pz = (nA[0] + nB[0]) / 700             # P(Z = pequeno)
print("Leitura 1: Z causa comum (T <- Z -> Y)")
dA = pA[0] * pz + pA[1] * (1 - pz)
dB = pB[0] * pz + pB[1] * (1 - pz)
print(f"P(Y=1 | do(A)) = {dA:.4f} ; P(Y=1 | do(B)) = {dB:.4f}")
print("Leitura 2: Z mediador (T -> Z -> Y)")
oA = sA.sum() / 350; oB = sB.sum() / 350
print(f"P(Y=1 | do(A)) = {oA:.4f} ; P(Y=1 | do(B)) = {oB:.4f}")
# Simulação do modelo estrutural da leitura 1
g = Gerador(2027); n = 10000
uz = g.unif(n); ut = g.unif(n); uy = g.unif(n)
z = np.where(uz < pz, 0, 1)                       # 0 = pequeno
eA = nA / (nA + nB)                               # P(T = A | Z)
tA = ut < eA[z]


def py(a, z):
    return np.where(a, pA[z], pB[z])


y = uy < py(tA, z)
ing = y[tA].mean() - y[~tA].mean()
aj = 0.0
for k in range(2):
    dk = y[tA & (z == k)].mean() - y[~tA & (z == k)].mean()
    aj += dk * np.mean(z == k)
yA = uy < py(True, z); yB = uy < py(False, z)     # intervenções
print(f"\nSimulação (n = {n}) da leitura 1")
print(f"Diferença ingênua P(Y|A) - P(Y|B)   : {ing:7.4f}")
print(f"Diferença ajustada (porta dos fundos): {aj:7.4f}")
print(f"Efeito causal simulado (do)          : "
      f"{yA.mean() - yB.mean():7.4f}")
print(f"Efeito causal exato                  : {dA - dB:7.4f}")
