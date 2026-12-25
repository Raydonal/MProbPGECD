"""Cap. 11: Bootstrap: a ideia em uma amostra assimétrica."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
n = 40
x = np.exp(g.normal(n))                 # amostra LogN(0, 1)
print(f"Amostra LogN(0,1), n = {n}: media {x.mean():.3f},"
      f" mediana {np.median(x):.3f}, DP {x.std(ddof=1):.3f}")
print(f"EP da media pelo TCL: s/raiz(n) ="
      f" {x.std(ddof=1) / np.sqrt(n):.3f}")
B = 2000
idx = np.floor(n * g.unif(B * n)).astype(int).reshape(B, n)
xb = x[idx]
mb = xb.mean(axis=1)
medb = np.median(xb, axis=1)
print(f"Bootstrap (B = {B}):")
print(f"  EP da media   = {mb.std(ddof=1):.3f}")
print(f"  EP da mediana = {medb.std(ddof=1):.3f}")
q = np.sort(mb)
print(f"  IC percentil 95% da media:   [{q[49]:.3f}; {q[1949]:.3f}]")
q = np.sort(medb)
print(f"  IC percentil 95% da mediana: [{q[49]:.3f}; {q[1949]:.3f}]")
ep = x.std(ddof=1) / np.sqrt(n)
print(f"  IC normal (TCL) da media:    [{x.mean() - 1.96 * ep:.3f};"
      f" {x.mean() + 1.96 * ep:.3f}]")
a = np.mean((mb - mb.mean()) ** 3) / mb.std() ** 3
print(f"  Assimetria das medias bootstrap = {a:.3f}")
print(f"Verdade: media {np.exp(0.5):.3f}, mediana 1.000")
