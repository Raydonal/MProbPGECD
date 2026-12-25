"""Cap. 5: Captura e recaptura: o tamanho de uma população."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import hypergeom  # noqa: E402

M, n, k = 60, 50, 12      # marcados, recapturados, marcados na 2a
print(f"M = {M} marcados, n = {n} recapturados, k = {k} com marca")
print(f"Lincoln-Petersen  M*n/k = {M * n / k:.1f}")
chap = (M + 1) * (n + 1) / (k + 1) - 1
print(f"Chapman (M+1)(n+1)/(k+1) - 1 = {chap:.1f}")

N = np.arange(M + n - k, 2001)
# P(K = k | N): hipergeométrica (população N, M marcados, amostra n)
L = hypergeom.pmf(k, N, M, n)
print("\nVerossimilhanca L(N) = P(K = 12 | N)")
for Nv in [150, 200, 240, 249, 250, 251, 300, 400, 600]:
    print(f"N = {Nv:4d}   L(N) = {hypergeom.pmf(k, Nv, M, n):.5f}")
imax = N[L >= L.max() * (1 - 1e-9)]
print(f"maximos em N = {imax.min()} e N = {imax.max()}")

# faixa plausível: N com P(K <= k) >= 0,025 e P(K >= k) >= 0,025
cdf = hypergeom.cdf(k, N, M, n)
sf = hypergeom.sf(k - 1, N, M, n)
ok = N[(cdf >= 0.025) & (sf >= 0.025)]
print(f"faixa plausivel (95%): N de {ok.min()} a {ok.max()}")
