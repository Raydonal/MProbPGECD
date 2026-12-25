"""Cap. 4: Sortear o próximo símbolo: inversão e núcleo."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

p = np.array([0.40, 0.25, 0.15, 0.10, 0.06, 0.04])
F = np.cumsum(p)


def inversao(u, F):
    """Menor k (1, 2, ...) com F[k] >= u; devolve k e comparações."""
    k = 0
    while F[k] < u:
        k += 1
    return k + 1, k + 1


R = 10000
g = Gerador(2027)
u = g.unif(R)
res = [inversao(ui, F) for ui in u]
x = np.array([r[0] for r in res])
comp = np.array([r[1] for r in res])
print("1. Inversão discreta, 10000 sorteios")
print("símbolo     " + " ".join(f"{k:7d}" for k in range(1, 7)))
print("prob.       " + " ".join(f"{v:7.4f}" for v in p))
freq = [np.mean(x == k) for k in range(1, 7)]
print("frequência  " + " ".join(f"{v:7.4f}" for v in freq))
print(f"comparações médias = {comp.mean():.4f}"
      f" (teoria: {np.sum(np.arange(1, 7) * p):.4f})")

pn = 0.75
kstar = int(np.argmax(F >= pn)) + 1
S = F[kstar - 1]
print(f"\n2. Núcleo com p = 0,75: k* = {kstar}, S = {S:.2f}")
xn = np.array([inversao(S * ui, F)[0] for ui in u])
alvo = p[:kstar] / S
freqn = [np.mean(xn == k) for k in range(1, kstar + 1)]
print("alvo        " + " ".join(f"{v:7.4f}" for v in alvo))
print("frequência  " + " ".join(f"{v:7.4f}" for v in freqn))
print(f"fora do núcleo: {np.mean(xn > kstar):.4f}")
