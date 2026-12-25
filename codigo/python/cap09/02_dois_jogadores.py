"""Cap. 9: Dois jogadores e a lei da esperança total."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Jogador I lança n moedas: Y caras. Jogador II lança Y moedas: X.
g = Gerador(2027)
R, n = 20000, 10
u = g.unif(2 * n * R).reshape(R, 2 * n)
Y = np.sum(u[:, :n] < 0.5, axis=1)
moedas = u[:, n:] < 0.5
usadas = np.arange(1, n + 1)[None, :] <= Y[:, None]
X = np.sum(moedas & usadas, axis=1)

print(f"{R} rodadas, n = {n}")
print("  k   #{Y=k}  E[X|Y=k] simulado  teoria k/2")
for k in range(2, 9):
    s = Y == k
    print(f"{k:3d} {np.sum(s):8d} {np.mean(X[s]):18.3f}"
          f" {k / 2:11.1f}")

medias = np.array([np.mean(X[Y == k]) if np.any(Y == k) else 0
                   for k in range(n + 1)])
ajust = medias[Y]
vt = np.mean((X - X.mean()) ** 2)
ve = np.mean((ajust - ajust.mean()) ** 2)
print(f"E[X]          simulado {X.mean():.4f}  teoria 2.5")
print(f"Var(X)        simulado {vt:.4f}  teoria 1.875")
print(f"Var(E[X|Y])   simulado {ve:.4f}  teoria 0.625")
print(f"E[Var(X|Y)]   simulado {vt - ve:.4f}  teoria 1.25")
