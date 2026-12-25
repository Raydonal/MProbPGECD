"""Cap. 2: Continuidade da probabilidade com lançamentos de moeda."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# A_n = {pelo menos uma cara nos n primeiros lançamentos} cresce
# para A = {alguma cara}; C_n = {as n primeiras são caras} decresce
# para {todas são caras}.
g = Gerador(2027)
M, K = 10000, 20
cara = (g.unif(M * K) < 0.5).reshape(M, K)   # linha = sequência
alguma = np.cumsum(cara, axis=1) > 0
todas = np.cumprod(cara, axis=1) == 1
print(" n  freq(A_n)  1-2^-n   freq(C_n)  2^-n")
for n in [1, 2, 5, 10, 20]:
    fa = alguma[:, n - 1].mean()
    fc = todas[:, n - 1].mean()
    print(f"{n:2d} {fa:10.4f} {1 - 0.5 ** n:8.4f} {fc:10.4f} "
          f"{0.5 ** n:8.6f}")
nunca = M - int(alguma[:, K - 1].sum())
print(f"sequências sem nenhuma cara em {K} lançamentos: {nunca}")
