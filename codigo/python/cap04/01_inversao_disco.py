"""Cap. 4: Simulando o tempo até a falha de um disco rígido."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import math  # noqa: E402
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Modelo: T ~ Weibull(forma k, escala eta), F(t) = 1 - exp(-(t/eta)^k)
k, eta, n = 1.5, 10.0, 10000
g = Gerador(2027)
u = g.unif(n)
# inversão: 1 - U tem a mesma lei de U
t = eta * (-np.log(u)) ** (1 / k)
print("Primeiros 5 uniformes:", np.round(u[:5], 4))
print("Tempos (anos)        :", np.round(t[:5], 3))
print(f"\nMédia simulada  = {t.mean():.3f} anos")
print(f"Média teórica   = {eta * math.gamma(1 + 1 / k):.3f} anos")
med = np.sort(t)[n // 2 - 1]
print(f"Mediana simulada= {med:.3f} anos")
print(f"Mediana teórica = {eta * math.log(2) ** (1 / k):.3f} anos")
for s in (1, 3, 5):
    teo = 1 - math.exp(-(s / eta) ** k)
    print(f"P(T <= {s}): simulada = {np.mean(t <= s):.4f}, "
          f"teórica = {teo:.4f}")
