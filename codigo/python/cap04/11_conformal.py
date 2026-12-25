"""Cap. 4: Predição conformal para um classificador."""
import sys
from math import ceil
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

K, alfa = 4, 0.1


def amostra(g, n):
    """Rótulos uniformes e probabilidades previstas (softmax)."""
    y = np.floor(K * g.unif(n)).astype(int)
    z = g.matriz_normal(n, K)
    z[np.arange(n), y] += 2.0
    e = np.exp(z)
    return y, e / e.sum(axis=1, keepdims=True)


def limiar(y, ph):
    n = len(y)
    s = np.sort(1 - ph[np.arange(n), y])
    k = ceil((n + 1) * (1 - alfa))
    return s[k - 1], k


g = Gerador(2027)
ycal, pcal = amostra(g, 500)
yte, pte = amostra(g, 2000)
q, k = limiar(ycal, pcal)
print("1. Calibração com n = 500, alfa = 0,1")
print(f"k = {k}, garantia k/(n+1) = {k / 501:.4f}, limiar = {q:.4f}")
C = (1 - pte) <= q
cob = np.mean(C[np.arange(2000), yte])
tam = C.sum(axis=1)
print("2. Teste com 2000 exemplos")
acc = np.mean(pte.argmax(1) == yte)
print(f"acurácia do maior escore = {acc:.4f}")
print(f"cobertura do conjunto    = {cob:.4f}")
print(f"tamanho médio            = {tam.mean():.4f}")
print("tamanhos 0 a 4: " + " ".join(f"{np.mean(tam == j):.4f}"
                                     for j in range(K + 1)))

print("\n3. Cobertura marginal: 2000 repetições, n = 50")
acertos = 0
for r in range(2000):
    y, ph = amostra(g, 51)
    q, k = limiar(y[:50], ph[:50])
    acertos += (1 - ph[50, y[50]]) <= q
print(f"k = {k}, garantia = {k / 51:.4f},"
      f" frequência = {acertos / 2000:.4f}")
