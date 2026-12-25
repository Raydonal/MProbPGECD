"""Cap. 2: Borel-Cantelli: quantas vezes ocorrem eventos raros?"""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
M, n = 1000, 2000
k = np.arange(1, n + 1)
for nome, p in [("p_k = 1/k^2", 1 / k ** 2), ("p_k = 1/k", 1 / k)]:
    A = np.empty((M, n), dtype=bool)
    for j in range(M):
        A[j] = g.unif(n) < p
    N = A.sum(axis=1)
    depois = A[:, 100:].any(axis=1).mean()
    print(nome)
    linhas = [(f"soma p_k (k <= {n})", p.sum()),
              (f"média de N_n em {M} trajet.", N.mean()),
              ("freq(algum A_k com k > 100)", depois),
              ("cota soma_(k>100) p_k", p[100:].sum())]
    for rot, v in linhas:
        print(f"  {rot:29s}= {v:.4f}")
