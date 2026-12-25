"""Cap. 14: Campanha de marketing: ajuste, IPW e aleatorização."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

px = np.array([0.5, 0.3, 0.2])         # engajamento baixo/médio/alto
e = np.array([0.2, 0.5, 0.8])          # P(T = 1 | X): propensão
p0 = np.array([0.05, 0.15, 0.30])      # P(Y(0) = 1 | X)
p1 = np.array([0.10, 0.20, 0.40])      # P(Y(1) = 1 | X)
ate = np.sum(px * (p1 - p0))
ing = (np.sum(px * e * p1) / np.sum(px * e)
       - np.sum(px * (1 - e) * p0) / np.sum(px * (1 - e)))
v1 = np.sum(px * (p1 / e + p0 / (1 - e))) - ate ** 2
print(f"Efeito médio (ATE) verdadeiro : {ate:.4f}")
print(f"Limite da diferença ingênua   : {ing:.4f}")


def amostra(g, n, aleat=False):
    ux = g.unif(n); ut = g.unif(n); uy = g.unif(n)
    x = (ux > px[0]).astype(int) + (ux > px[0] + px[1])
    t = ut < 0.5 if aleat else ut < e[x]
    y = np.where(t, uy < p1[x], uy < p0[x])
    return x, t, y


def estima(d):
    x, t, y = d
    ing = y[t].mean() - y[~t].mean()
    aj = 0.0; eh = np.zeros(len(x))
    for k in range(3):
        a = x == k
        aj += (y[a & t].mean() - y[a & ~t].mean()) * a.mean()
        eh[a] = t[a].mean()
    ht = np.mean(t * y / e[x] - (1 - t) * y / (1 - e[x]))
    hte = np.mean(t * y / eh - (1 - t) * y / (1 - eh))
    w1 = t / e[x]; w0 = (1 - t) / (1 - e[x])
    haj = np.sum(w1 * y) / np.sum(w1) - np.sum(w0 * y) / np.sum(w0)
    return dict(ing=ing, aj=aj, ht=ht, hte=hte, haj=haj)


g = Gerador(2027)
r = estima(amostra(g, 5000))
print("\nUma amostra observacional (n = 5000)")
print(f"Diferença ingênua             : {r['ing']:.4f}")
print(f"Ajuste por estratos           : {r['aj']:.4f}")
print(f"IPW com e(x) conhecido        : {r['ht']:.4f}")
print(f"IPW com e(x) estimado         : {r['hte']:.4f}")
print(f"IPW normalizado (Hájek)       : {r['haj']:.4f}")
B = 200; n = 2000; M = np.zeros((B, 3))
for b in range(B):
    d = estima(amostra(g, n))
    M[b] = [d["ing"], d["aj"], d["ht"]]
print(f"\n{B} réplicas com n = {n}: média (desvio-padrão)")
nm = ["ingênuo", "ajuste ", "IPW    "]
for j in range(3):
    m, s = M[:, j].mean(), M[:, j].std(ddof=1)
    print(f"{nm[j]} : {m:.4f} ({s:.4f})")
print(f"DP teórico do IPW: {np.sqrt(v1 / n):.4f}")
xa, ta, ya = amostra(g, 5000, aleat=True)
print(f"\nExperimento aleatorizado (n = 5000): "
      f"{ya[ta].mean() - ya[~ta].mean():.4f}")
# Positividade quase violada: propensões (eps, 0.5, 1 - eps)
print("\nDP teórico do IPW (n = 2000), propensões (eps; 0,5; 1-eps)")
for ep in (0.3, 0.1, 0.01):
    ee = np.array([ep, 0.5, 1 - ep])
    v = np.sum(px * (p1 / ee + p0 / (1 - ee))) - ate ** 2
    print(f"eps = {ep:.2f} : {np.sqrt(v / 2000):.4f}")
