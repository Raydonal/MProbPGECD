"""Cap. 5: Superdispersão: acidentes de operárias."""
import sys
from math import exp
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402

# Greenwood e Yule (1920): acidentes por operária em 5 semanas,
# 647 mulheres numa fábrica de munição (classes 0, 1, ..., 5)
obs = np.array([447, 132, 42, 21, 3, 2])
k = np.arange(len(obs))
n = obs.sum()
m = (k * obs).sum() / n
v = ((k - m)**2 * obs).sum() / (n - 1)
print(f"n = {n}, media = {m:.4f}, var = {v:.4f}, "
      f"var/media = {v / m:.2f}")

# Poisson com a mesma média
fp = np.empty(6)
fp[0] = exp(-m)
for j in range(1, 6):
    fp[j] = fp[j - 1] * m / j
# Binomial negativa (r, p) pelo método dos momentos:
# média r(1-p)/p, variância r(1-p)/p^2  =>  p = m/v, r = m p/(1-p)
p = m / v
r = m * p / (1 - p)
fn = np.empty(6)
fn[0] = p**r
for j in range(1, 6):
    fn[j] = fn[j - 1] * (j - 1 + r) / j * (1 - p)
print(f"binomial negativa: r = {r:.3f}, p = {p:.3f}")
print(f"(mistura Poisson-gama: lambda ~ "
      f"Gama({r:.3f}, {p / (1 - p):.3f}))")
print("  k  observado  Poisson   BN")
for j in range(6):
    ult = j == 5
    ep = n * (1 - fp[:5].sum()) if ult else n * fp[j]
    en = n * (1 - fn[:5].sum()) if ult else n * fn[j]
    rot = " 5+" if ult else f"{j:3d}"
    print(f"{rot} {obs[j]:10d} {ep:8.1f} {en:7.1f}")
for nome, f in [("Poisson", fp), ("BN", fn)]:
    e = n * np.append(f[:5], 1 - f[:5].sum())
    o = obs.astype(float)
    # agrupa 3+ para ter esperados razoáveis
    e3 = np.append(e[:3], e[3:].sum())
    o3 = np.append(o[:3], o[3:].sum())
    print(f"qui-quadrado {nome} (classes 0,1,2,3+) = "
          f"{((o3 - e3)**2 / e3).sum():.1f}")
