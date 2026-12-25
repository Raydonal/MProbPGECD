"""Cap. 14: Critério da porta da frente: fumo, alcatrão e câncer."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# U latente (genótipo) -> X (fumar), U -> Y (câncer), X -> M -> Y
pU = 0.5; pX = np.array([0.2, 0.8])    # P(X = 1 | U = 0, 1)
pM = np.array([0.05, 0.95])            # P(M = 1 | X = 0, 1)


def pY(m, u):
    return 0.10 + 0.15 * np.asarray(m) + 0.40 * np.asarray(u)


def do1(x):
    pm = pM[x]
    mm = np.array([0, 1])
    return np.sum(np.array([1 - pm, pm])
                  * (pY(mm, 0) * (1 - pU) + pY(mm, 1) * pU))


def obs(x):                            # P(Y = 1 | X = x)
    a = pX[1] * pU; b = pX[0] * (1 - pU)
    if x == 1:
        pux = a / (a + b)
    else:
        pux = (1 - pX[1]) * pU / ((1 - pX[1]) * pU
                                  + (1 - pX[0]) * (1 - pU))
    pm = pM[x]
    w = np.outer([1 - pm, pm], [1 - pux, pux])
    v = np.array([[pY(i, j) for j in (0, 1)] for i in (0, 1)])
    return np.sum(w * v)


print("Valores exatos")
print(f"P(Y=1 | X=1) - P(Y=1 | X=0)         = {obs(1) - obs(0):.4f}")
print(f"P(Y=1 | do(X=1)) - P(Y=1 | do(X=0)) = {do1(1) - do1(0):.4f}")
# Simulação e estimador da porta da frente
g = Gerador(2027); n = 20000
u = g.unif(n) < pU
x = g.unif(n) < pX[u.astype(int)]
um = g.unif(n); uy = g.unif(n)
m = um < pM[x.astype(int)]
y = uy < pY(m, u)


def frente(xx):
    s = 0.0
    for mm in (False, True):
        pmx = np.mean(m[x == xx] == mm)
        inner = 0.0
        for x2 in (False, True):
            sel = (m == mm) & (x == x2)
            inner += y[sel].mean() * np.mean(x == x2)
        s += pmx * inner
    return s


y1 = uy < pY(um < pM[1], u); y0 = uy < pY(um < pM[0], u)
print(f"\nSimulação (n = {n})")
ingenua = y[x].mean() - y[~x].mean()
print(f"Diferença ingênua          : {ingenua:.4f}")
print(f"Estimador da porta da frente: "
      f"{frente(True) - frente(False):.4f}")
print(f"Efeito simulado via do      : {y1.mean() - y0.mean():.4f}")
