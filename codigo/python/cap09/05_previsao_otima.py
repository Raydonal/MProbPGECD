"""Cap. 9: Previsão ótima: E[Y|X] contra outros previsores."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Y = sen(2 pi X) + 0.5 e,  X ~ U(0,1): E[Y|X] = sen(2 pi X)
g = Gerador(2027)
n, sigma = 2000, 0.5
x = g.unif(2 * n)
e = g.normal(2 * n)
m = np.sin(2 * np.pi * x)
y = m + sigma * e
xt, yt, xv, yv, mv = x[:n], y[:n], x[n:], y[n:], m[n:]


def eqm(prev):
    return np.mean((yv - prev)**2)


b = (np.mean((xt - xt.mean()) * (yt - yt.mean()))
     / np.mean((xt - xt.mean())**2))
a = yt.mean() - b * xt.mean()
print(f"EQM no conjunto de teste (n = {n}):")
print(f"  constante (média)   : {eqm(np.full(n, yt.mean())):.4f}")
print(f"  reta de MQ          : {eqm(a + b * xv):.4f}")
for k in [2, 5, 10, 20, 50, 200]:
    ct = np.floor(k * xt).astype(int)
    cv = np.floor(k * xv).astype(int)
    soma = np.bincount(ct, weights=yt, minlength=k)
    cont = np.bincount(ct, minlength=k)
    med = np.where(cont > 0, soma / np.maximum(cont, 1), yt.mean())
    print(f"  partição, k = {k:3d}   : {eqm(med[cv]):.4f}")
print(f"  E[Y|X] verdadeira   : {eqm(mv):.4f}"
      f"  (teoria {sigma**2:.2f})")
