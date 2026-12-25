"""Cap. 5: Poisson em dados clássicos: Bortkiewicz e Rutherford."""
import sys
from math import exp
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402


def ajuste(nome, contagens, ult):
    """Ajusta Poisson; a classe 'ult' agrupa 'ult ou mais'."""
    k = np.arange(len(contagens))
    c = np.array(contagens)
    n = c.sum()
    media = (k * c).sum() / n
    var = ((k - media)**2 * c).sum() / (n - 1)
    f = np.empty(ult + 1)
    f[0] = exp(-media)
    for j in range(1, ult + 1):
        f[j] = f[j - 1] * media / j
    f[ult] = 1 - f[:ult].sum()
    obs = np.append(c[:ult], c[ult:].sum())
    esp = n * f
    print(f"{nome}: n = {n}, media = {media:.3f}, var = {var:.3f}")
    print("  k  observado  esperado")
    for j in range(ult + 1):
        rot = f"{j:2d}+" if j == ult else f"{j:3d}"
        print(f"{rot} {obs[j]:10d} {esp[j]:9.1f}")
    qui = ((obs - esp)**2 / esp).sum()
    print(f"qui-quadrado de Pearson = {qui:.2f} ({ult - 1} g.l.)\n")


# Bortkiewicz (1898): mortes por coice de cavalo, 10 corpos x 20 anos
ajuste("Bortkiewicz", [109, 65, 22, 3, 1], 3)
# Rutherford e Geiger (1910): partículas alfa,
# 2608 intervalos de 7,5 s
ajuste("Rutherford-Geiger",
       [57, 203, 383, 525, 532, 408, 273, 139, 45, 27, 10, 4,
        0, 1, 1],
       10)
