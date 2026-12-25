"""Cap. 9: A atenção como regressão de núcleo no círculo."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.integrate import quad  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Chaves K = (cos T, sen T), T ~ U(0, 2 pi); V = cos T + 0,3 e.
# Consulta q = (1, 0); pesos exp(<q, K> / tau) = exp(kappa cos T).


def bes(m, kap):  # (1/pi) int_0^pi e^{kap cos t} cos(mt)
    return quad(lambda t: np.exp(kap * np.cos(t)) * np.cos(m * t),
                0, np.pi)[0] / np.pi


g = Gerador(2027)
n, R = 200, 500
kaps = [1, 4, 16, 64]
saida = np.zeros((R, len(kaps)))
for r in range(R):
    t = 2 * np.pi * g.unif(n)
    v = np.cos(t) + 0.3 * g.normal(n)
    for j, k in enumerate(kaps):
        w = np.exp(k * (np.cos(t) - 1))  # o fator e^{-kappa} cancela
        saida[r, j] = np.sum(w * v) / np.sum(w)
print(f"Alvo E[V | K = q] = 1; n = {n} chaves; {R} repetições")
print("kappa = 1/tau  teoria I1/I0  média    viés     dp")
for j, k in enumerate(kaps):
    A = bes(1, k) / bes(0, k)
    s = saida[:, j]
    print(f"{k:8g} {A:13.4f} {s.mean():8.4f} {s.mean() - 1:8.4f}"
          f" {s.std(ddof=1):7.4f}")
