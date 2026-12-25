"""Cap. 4: Calibração de previsões com a transformada integral."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import math  # noqa: E402
import numpy as np  # noqa: E402
from scipy.stats import norm  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

n_cal, n_tes = 2000, 2000
n = n_cal + n_tes
g = Gerador(2027)
x = g.unif(n)                       # atributo
z = g.normal(n)
mu, s = 2 * x, 0.5 + x              # Y | x ~ N(2x, (0,5 + x)^2)
y = mu + s * z
vA = norm.cdf((y - mu) / s)         # modelo A: correto
vB = norm.cdf((y - mu) / 0.5)       # modelo B: desvio fixo 0,5
cal, tes = slice(0, n_cal), slice(n_cal, n)


def decis(v):
    return np.bincount(np.minimum((10 * v).astype(int), 9),
                       minlength=10)


print(f"Amostra de teste: {n_tes} previsões (esperado 200/decil)")
print("Decis do PIT, modelo A:", " ".join(map(str, decis(vA[tes]))))
print("Decis do PIT, modelo B:", " ".join(map(str, decis(vB[tes]))))
covA = np.mean((vA[tes] >= 0.05) & (vA[tes] <= 0.95))
covB = np.mean((vB[tes] >= 0.05) & (vB[tes] <= 0.95))
print(f"Cobertura do intervalo de 90%: A = {covA:.4f};"
      f" B = {covB:.4f}")
# cobertura teórica de B: média em x de 2 Phi(0,5 z_0,95 / s) - 1
xs = (np.arange(100000) + 0.5) / 100000
teo = np.mean(2 * norm.cdf(0.5 * norm.ppf(0.95) / (0.5 + xs)) - 1)
print(f"Cobertura teórica de B = {teo:.4f}")
# recalibração conformal de B com os PIT da amostra de calibração
v = np.sort(vB[cal])
k_lo = math.floor((n_cal + 1) * 0.05)
k_hi = math.ceil((n_cal + 1) * 0.95)
q_lo, q_hi = v[k_lo - 1], v[k_hi - 1]
print(f"Postos k = {k_lo} e {k_hi}; quantis do PIT:"
      f" {q_lo:.5f} e {q_hi:.5f}")
covR = np.mean((vB[tes] >= q_lo) & (vB[tes] <= q_hi))
print(f"Cobertura de B recalibrado no teste = {covR:.4f}")
largA = np.mean(2 * norm.ppf(0.95) * s[tes])
largR = 0.5 * (norm.ppf(q_hi) - norm.ppf(q_lo))
print(f"Largura média: A = {largA:.3f}; B recalibrado = {largR:.3f}")
ok = (vB[tes] >= q_lo) & (vB[tes] <= q_hi)
xt = x[tes]
c1, c2 = np.mean(ok[xt < 0.5]), np.mean(ok[xt >= 0.5])
print(f"Cobertura de B recalibrado: x < 0,5: {c1:.4f};"
      f" x >= 0,5: {c2:.4f}")
