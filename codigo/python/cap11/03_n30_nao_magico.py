"""Cap. 11: n = 30 não é mágico: cobertura do intervalo t."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import t as tdist  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
R = 5000
print("IC t de 95% para a media")
print("Modelo        n   cobertura    IC < mu   IC > mu")
for nome in ("Normal", "Exp(1)", "LogN(0;1,5)"):
    for n in (10, 30, 200):
        if nome == "Normal":
            x = g.normal(R * n).reshape(R, n); mu = 0.0
        elif nome == "Exp(1)":
            x = -np.log(g.unif(R * n)).reshape(R, n); mu = 1.0
        else:
            x = np.exp(1.5 * g.normal(R * n)).reshape(R, n)
            mu = np.exp(1.5 ** 2 / 2)
        m = x.mean(axis=1)
        s = x.std(axis=1, ddof=1)
        h = tdist.ppf(0.975, n - 1) * s / np.sqrt(n)
        esq = np.mean(m + h < mu)   # intervalo todo abaixo de mu
        dir_ = np.mean(m - h > mu)  # intervalo todo acima de mu
        print(f"{nome:12s}{n:4d}{1 - esq - dir_:11.3f}"
              f"{esq:11.3f}{dir_:11.3f}")
