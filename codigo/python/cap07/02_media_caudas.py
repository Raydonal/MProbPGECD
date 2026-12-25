"""Cap. 7: Esperança como área: a fórmula das caudas."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import norm  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# (a) Variável mista Y = min(U, 1/2): F(y) = y em [0, 1/2), salto 1/2
m = 200000
t = (np.arange(m) + 0.5) * (0.5 / m)          # ponto médio em [0,1/2]
area = np.sum(1 - t) * (0.5 / m)               # integral de 1 - F
print("(a) Y = min(U, 1/2), mista")
print(f"    integral de P(Y > t): {area:.6f}   (exato 3/8 = 0.375)")
g = Gerador(2027)
u = g.unif(100000)
y = np.minimum(u, 0.5)
print(f"    média de 100000 simulações: {y.mean():.4f}")

# (b) X ~ N(1, 1): E X = int_0^inf (1-F) - int_{-inf}^0 F
h = 1e-3
tp = (np.arange(20000) + 0.5) * h              # [0, 20]
tn = -(np.arange(20000) + 0.5) * h             # [-20, 0]
direita = np.sum(norm.sf(tp, 1, 1)) * h
esquerda = np.sum(norm.cdf(tn, 1, 1)) * h
print("(b) X ~ N(1, 1)")
print(f"    área à direita  = {direita:.6f}")
print(f"    área à esquerda = {esquerda:.6f}")
print(f"    diferença       = {direita - esquerda:.6f}")

# (c) Geométrica no {1,2,...}: E N = soma de P(N >= k)
p = 0.2
cauda = sum((1 - p) ** (k - 1) for k in range(1, 400))
print(f"(c) N ~ Geo(0,2): soma das caudas = {cauda:.6f} = 1/p")
