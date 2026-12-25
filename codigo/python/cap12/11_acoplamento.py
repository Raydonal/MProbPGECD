"""Cap. 12: Acoplamento e a velocidade de convergência (clima)."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

P = np.array([[0.7, 0.2, 0.1], [0.3, 0.4, 0.3], [0.2, 0.3, 0.5]])
pi_ = np.array([21, 13, 12]) / 46
# distância de variação total d(n) = max_i ||P^n(i, .) - pi||_VT
Q = np.eye(3)
d = np.zeros(8)
for n in range(8):
    Q = Q @ P
    d[n] = np.max(0.5 * np.abs(Q - pi_).sum(axis=1))
# acoplamento: X parte do sol, Y da chuva; independentes até se
# encontrarem. P(T > n) limita a distância entre as leis.
g = Gerador(2027)
C = 5000
Tenc = np.zeros(C)
acum = np.cumsum(P, axis=1)
for c in range(C):
    x, y, t = 0, 2, 0
    while x != y:
        u = g.unif(2)
        t += 1
        x = int(np.argmax(u[0] < acum[x]))
        y = int(np.argmax(u[1] < acum[y]))
    Tenc[c] = t
print(f"{'n':>3} {'d(n) exata':>12} {'P(T > n)':>12}")
for n in range(1, 9):
    print(f"{n:3d} {d[n - 1]:12.5f} {np.mean(Tenc > n):12.4f}")
print(f"Tempo médio de encontro: {Tenc.mean():.3f} passos")
ev = np.sort(np.abs(np.linalg.eigvals(P)))[::-1][1]
print(f"Razão d(8)/d(7) = {d[7] / d[6]:.4f} (segundo autovalor: "
      f"{ev:.4f})")
