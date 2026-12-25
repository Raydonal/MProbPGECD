"""Cap. 5: Pronto-socorro: exponencial, Poisson e gama."""
import sys
from math import exp
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
# 6 pacientes/hora, 1000 horas
lam, H = 6.0, 1000
gaps = -np.log(g.unif(7000)) / lam
t = np.cumsum(gaps)
t = t[t < H]
gaps = gaps[:len(t)]
print(f"{len(t)} chegadas em {H} horas")

# contagens por hora
N = np.bincount(np.floor(t).astype(int), minlength=H)
print(f"contagem por hora: media = {N.mean():.3f}, "
      f"var = {N.var(ddof=1):.3f}")
f = np.empty(30)
f[0] = exp(-lam)
for k in range(1, 30):
    f[k] = f[k - 1] * lam / k
print(f"P(N > 10): simulada {np.mean(N > 10):.4f}  "
      f"Poisson {1 - f[:11].sum():.4f}")
print(f"P(N = 0):  simulada {np.mean(N == 0):.4f}  "
      f"Poisson {f[0]:.4f}")

# intervalos entre chegadas
print(f"\nintervalo medio = {60 * gaps.mean():.2f} min (teoria 10)")
print(f"P(intervalo > 20 min): simulada {np.mean(gaps > 1 / 3):.4f}"
      f"  teoria {exp(-2):.4f}")

# tempo até o 10o paciente: soma de 10 exponenciais ~ Gama(10, 6)
T10 = gaps[:10 * (len(gaps) // 10)].reshape(-1, 10).sum(axis=1)
fp9 = np.empty(10)
fp9[0] = exp(-9.0)
for k in range(1, 10):
    fp9[k] = fp9[k - 1] * 9.0 / k
print(f"\nT10: media = {T10.mean():.3f} h (teoria 10/6 = 1,667)")
print(f"P(T10 <= 1,5 h): simulada {np.mean(T10 <= 1.5):.4f}  "
      f"teoria P(Poi(9) >= 10) = {1 - fp9.sum():.4f}")

# paradoxo da inspeção: intervalo que contém um instante fixo
inst = np.arange(H - 1) + 0.5
idx = np.searchsorted(t, inst)
ok = (idx > 0) & (idx < len(t))
comp = t[idx[ok]] - t[idx[ok] - 1]
print(f"\nintervalo que contem a inspecao: "
      f"media = {60 * comp.mean():.2f} min (teoria 20)")
