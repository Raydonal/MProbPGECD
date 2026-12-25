"""Cap. 2: Borel-Cantelli e um aprendiz que só erra finitas vezes."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Classe H de 101 limiares h_j(x) = 1{x >= j/100}; X ~ U(0,1) e
# Y = 1{X >= 0,37} (o limiar verdadeiro está em H). Risco do
# limiar j: R = |j/100 - 0,37|. A cada n o aprendiz sorteia um
# limiar consistente com os n primeiros dados. "Erro grave" em n:
# R > 0,05, isto é, |j - 37| > 5.
g = Gerador(2027)
M, N = 200, 500
grade = np.arange(101) / 100
verdade = grade[37]
grave = np.zeros((M, N), dtype=bool)
for m in range(M):
    L, U = -np.inf, np.inf
    for n in range(N):
        x, u = g.unif(2)
        if x >= verdade:
            U = min(U, x)
        else:
            L = max(L, x)
        cons = np.flatnonzero((grade > L) & (grade <= U))
        j = cons[int(np.floor(u * len(cons)))]
        grave[m, n] = abs(j - 37) > 5
cont = grave.sum(axis=1)
ult = np.array([np.flatnonzero(r).max() + 1 if r.any() else 0
                for r in grave])
print(f"{M} trajetórias de {N} passos; |H| = 101, eps = 0,05")
print(f"média de erros graves por trajetória = {cont.mean():.2f}")
print(f"  cota soma_n 2*0,94^n = {2 * 0.94 / 0.06:.2f}")
print(f"maior instante de erro grave        = {ult.max()}")
tarde = (ult > 100).mean()
print(f"freq(erro grave após n = 100)       = {tarde:.3f}")
print(f"  cota soma_(n>100) 2*0,94^n = {2 * 0.94 ** 101 / 0.06:.4f}")
for n in [5, 20, 50]:
    fr, cota = grave[:, n - 1].mean(), min(1, 2 * 0.94 ** n)
    print(f"P(erro grave em n = {n:2d}): freq = {fr:.3f}"
          f", cota = {cota:.3f}")
