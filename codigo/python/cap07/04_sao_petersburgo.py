"""Cap. 7: O paradoxo de São Petersburgo."""
import sys
from math import log
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Prêmio 2^K, K = número de lançamentos até a 1a cara
g = Gerador(2027)
n = 1000000
u = g.unif(n)
k = 1 + np.floor(np.log(u) / log(0.5))
premio = 2.0 ** k
media = np.cumsum(premio) / np.arange(1, n + 1)
print("        n   média amostral   média/log2(n)")
for j in [100, 1000, 10000, 100000, 1000000]:
    mj = media[j - 1]
    print(f"{j:9d} {mj:16.2f} {mj / np.log2(j):15.3f}")
print(f"Maior prêmio observado: {premio.max():.0f}")

# Banca com fortuna limitada 2^m: valor esperado = m + 1
print("\nBanca com 2^m reais: E(prêmio) = m + 1")
for m in [10, 20, 30, 40]:
    print(f"m = {m}: banca = {2.0 ** m:.3g}, valor justo = {m + 1}")

# Preço máximo para um jogador com utilidade log (Bernoulli):
# resolve E log(w - c + 2^K) = log w
kk = np.arange(1, 400)
pk = 0.5 ** kk


def excesso(c, w):
    return np.sum(pk * np.log(w - c + 2.0 ** kk)) - log(w)


print("\nUtilidade logarítmica: preço máximo c(w)")
for w in [10, 100, 1000, 1e6]:
    a, b = 0.0, w + 1.99
    for _ in range(80):
        c = (a + b) / 2
        if excesso(c, w) > 0:
            a = c
        else:
            b = c
    print(f"riqueza w = {w:9.0f}: c = {c:6.2f}")
