"""Cap. 6: Normal multivariada, branqueamento e condicional."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import chi2  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
n = 100000
mu = np.array([1.0, -1.0])
S = np.array([[4.0, 1.2], [1.2, 1.0]])
L = np.linalg.cholesky(S)          # S = L L^T, L triangular inferior
print("(1) X = mu + L Z, com S = L L^T (Cholesky)")
print(f"  L = [{L[0, 0]:.1f} {L[0, 1]:.1f}; "
      f"{L[1, 0]:.1f} {L[1, 1]:.1f}]")
z = g.matriz_normal(n, 2)
x = z @ L.T + mu
print(f"  média amostral     = ({x[:, 0].mean():.4f}, "
      f"{x[:, 1].mean():.4f})")
v = np.cov(x.T)
print(f"  cov. amostral      = [{v[0, 0]:.4f} {v[0, 1]:.4f}; "
      f"{v[1, 0]:.4f} {v[1, 1]:.4f}]")

print("\n(2) Branqueamento W = L^{-1}(X - mu)")
w = np.linalg.solve(L, (x - mu).T).T
vw = np.cov(w.T)
print(f"  cov. amostral de W = [{vw[0, 0]:.4f} {vw[0, 1]:.4f}; "
      f"{vw[1, 0]:.4f} {vw[1, 1]:.4f}]")
d2 = (w ** 2).sum(axis=1)          # distância de Mahalanobis^2
q95 = chi2.ppf(0.95, 2)
print(f"  P(D2 > {q95:.4f}) simulada = {np.mean(d2 > q95):.4f}  "
      f"(exata 0,05)")

print("\n(3) Condicional de X1 dado X2 = 0 (janela |X2| < 0,05)")
jan = np.abs(x[:, 1]) < 0.05
m_t = mu[0] + S[0, 1] / S[1, 1] * (0 - mu[1])
v_t = S[0, 0] - S[0, 1] ** 2 / S[1, 1]
print(f"  pontos na janela   = {jan.sum()}")
print(f"  média: simulada {x[jan, 0].mean():.4f}, teoria {m_t:.4f}")
print(f"  var.:  simulada {x[jan, 0].var(ddof=1):.4f}, "
      f"teoria {v_t:.4f}")

print("\n(4) Processo gaussiano, k(s,t) = exp(-(s-t)^2/2)")


def k(a, b):
    return np.exp(-np.subtract.outer(a, b) ** 2 / 2)


s_obs = np.array([0.0, 1.0])
y_obs = np.array([1.0, 0.5])
K = k(s_obs, s_obs)
for s0 in (0.5, 3.0):
    ks = k(np.array([s0]), s_obs)
    m = (ks @ np.linalg.solve(K, y_obs))[0]
    vv = 1 - (ks @ np.linalg.solve(K, ks.T))[0, 0]
    print(f"  s* = {s0:.1f}: média {m:.4f}, variância {vv:.4f}")
