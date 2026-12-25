"""Cap. 12: Chamadas numa central: Poisson, afinamento e picos."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import math  # noqa: E402
import numpy as np  # noqa: E402
from scipy.integrate import quad  # noqa: E402
from scipy.stats import poisson  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def lam(t):                                  # chamadas/hora
    return 20 + 40 * math.sin(math.pi * (t - 8) / 5) ** 2


lmax = 60                                    # cota superior de lam
Lam = quad(lam, 8, 18)[0]
Lpico = quad(lam, 10, 11)[0]
print(f"Esperado no dia (8h-18h): {Lam:.2f} chamadas")
print(f"Esperado entre 10h e 11h: {Lpico:.2f} chamadas")
print(f"P(N[10,11) >= 70) Poisson exata: {poisson.sf(69, Lpico):.4f}")
# Simulação de 200 dias por afinamento (Lewis-Shedler)
g = Gerador(2027)
D, pu = 200, 0.1  # 10% das chamadas urgentes
tot, pico, urg, comuns = (np.zeros(D) for _ in range(4))
for d in range(D):
    t = 8.0
    while True:
        # candidato: Poisson(60)
        t = t - math.log(g.unif(1)[0]) / lmax
        if t >= 18:
            break
        if g.unif(1)[0] < lam(t) / lmax:  # aceita com prob lam/lmax
            tot[d] += 1
            if 10 <= t < 11:
                pico[d] += 1
            if g.unif(1)[0] < pu:
                urg[d] += 1
            else:
                comuns[d] += 1
print(f"\n{D} dias simulados")
print(f"Total diário : média {tot.mean():.2f}, "
      f"variância {tot.var(ddof=1):.2f}")
print(f"Pico 10h-11h : média {pico.mean():.2f}, "
      f"P(>= 70) = {np.mean(pico >= 70):.4f}")
print(f"Urgentes     : média {urg.mean():.2f}, "
      f"variância {urg.var(ddof=1):.2f}")
r = np.corrcoef(urg, comuns)[0, 1]
print(f"Corr(urgentes, comuns) = {r:.3f}")
