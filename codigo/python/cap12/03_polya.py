"""Cap. 12: Pólya: o bêbado volta para casa? E o pássaro?"""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.special import gammaln  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def u1(n):                                   # P(S_2n = 0) em Z
    return np.exp(gammaln(2 * n + 1) - 2 * gammaln(n + 1)
                  - 2 * n * np.log(2))


def p3(n):  # soma sobre i + j + k = n
    j = np.repeat(np.arange(n + 1), n + 1)
    k = np.tile(np.arange(n + 1), n + 1)
    ok = j + k <= n
    j, k = j[ok], k[ok]
    lm = (gammaln(n + 1) - gammaln(j + 1) - gammaln(k + 1)
          - gammaln(n - j - k + 1) - n * np.log(3))
    return u1(n) * np.sum(np.exp(2 * lm))


N = 500
nn = np.arange(1, N + 1)
pd = np.column_stack([u1(nn), u1(nn) ** 2, [p3(m) for m in nn]])
print("Número esperado de retornos à origem até o passo 2N")
print(f"{'2N':>6} {'d = 1':>10} {'d = 2':>10} {'d = 3':>10}")
for m in (10, 100, 500):
    s = pd[:m].sum(axis=0)
    print(f"{2 * m:6d} {s[0]:10.4f} {s[1]:10.4f} {s[2]:10.4f}")
s3 = pd[:, 2].sum()
print(f"d = 3: 1 - 1/(1 + soma) = {1 - 1 / (1 + s3):.4f} "
      "(limite: 0,3405)")
# Simulação: fração de passeios que voltam à origem em 1000 passos
g = Gerador(2027)
W, passos = 1000, 1000
print(f"\nFração que volta à origem em {passos} passos "
      f"({W} passeios)")
for d in (1, 2, 3):
    dirs = np.floor(2 * d * g.unif(W * passos)).astype(int)
    dirs = dirs.reshape(W, passos)           # 0..2d-1
    eixo = dirs // 2
    sinal = 2 * (dirs % 2) - 1
    pos = np.zeros((W, passos, d))
    for a in range(d):
        pos[:, :, a] = np.cumsum(sinal * (eixo == a), axis=1)
    volta = np.any(np.abs(pos).sum(axis=2) == 0, axis=1)
    print(f"d = {d}: {volta.mean():.3f}")
