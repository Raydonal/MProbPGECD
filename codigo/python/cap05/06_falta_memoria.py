"""Cap. 5: Falta de memória: exponencial, Weibull e Pareto."""
import sys
from math import exp, gamma
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
n = 100000
c = 1 / gamma(1.5)                       # escala da Weibull (média 1)
amostras = {
    "Exp(1)": -np.log(g.unif(n)),
    "Weibull(k=2)": c * np.sqrt(-np.log(g.unif(n))),
    "Lomax(3; 2)": 2 * (g.unif(n)**(-1 / 3) - 1),
}
teoria = {
    "Exp(1)": lambda s: (exp(-1), 1.0),
    "Weibull(k=2)": lambda s: (exp(-((s + 1)**2 - s**2) / c**2),
                               None),
    "Lomax(3; 2)": lambda s: (((2 + s) / (3 + s))**3, (2 + s) / 2),
}
print("Todas com media 1. Idade s = tempo ja vivido.")
for nome, t in amostras.items():
    print(f"\n{nome}: media amostral = {t.mean():.3f}")
    print("   s  P(T>s+1|T>s)  teoria   vida residual media")
    for s in [0, 0.5, 1, 2]:
        viv = t[t > s]
        pc = np.mean(viv > s + 1)
        p_teo, r_teo = teoria[nome](s)
        rt = "" if r_teo is None else f" (teoria {r_teo:.2f})"
        print(f"{s:4.1f} {pc:12.4f} {p_teo:8.4f} "
              f"{(viv - s).mean():9.3f}{rt}")
