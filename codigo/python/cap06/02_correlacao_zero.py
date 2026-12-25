"""Cap. 6: Correlação zero não é independência."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import norm  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
n = 100000
x = g.normal(n)
y = x ** 2
print("(1) X ~ N(0,1) e Y = X^2")
r_xy = np.corrcoef(x, y)[0, 1]
print(f"  correlação amostral(X, Y)   = {r_xy:.4f}")
a = np.abs(x) <= 0.5
b = y > 1
print(f"  P(|X| <= 0,5 e Y > 1)       = {np.mean(a & b):.4f}")
print(f"  P(|X| <= 0,5) * P(Y > 1)    = {a.mean() * b.mean():.4f}")

# (2) marginais normais, conjunta não normal: W = S X
s = np.where(g.unif(n) < 0.5, -1.0, 1.0)
w = s * x
print("\n(2) W = S X, S = +-1 com prob. 1/2, independente de X")
print(f"  P(W <= 1) simulada          = {np.mean(w <= 1):.4f}")
print(f"  Phi(1)                      = {norm.cdf(1):.4f}")
r_xw = np.corrcoef(x, w)[0, 1]
print(f"  correlação amostral(X, W)   = {r_xw:.4f}")
print(f"  P(X + W = 0) simulada       = {np.mean(x + w == 0):.4f}")
p_abs = np.mean(np.abs(w) == np.abs(x))
print(f"  P(|W| = |X|)                = {p_abs:.4f}")
