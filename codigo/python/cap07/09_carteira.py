"""Cap. 7: Diversificação: a variância de uma soma."""
import sys
from math import sqrt
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# d ativos, cada um com DP 20% a.a. e correlação comum rho;
# carteira de pesos iguais: Var = s^2 (1/d + (1 - 1/d) rho)
s = 0.20
print("DP (% a.a.) da carteira de pesos iguais")
print("    d   rho=0   rho=0,3   rho=0,6")
for d in [1, 2, 5, 10, 30, 100]:
    lin = [100 * sqrt(s ** 2 * (1 / d + (1 - 1 / d) * r))
           for r in (0, 0.3, 0.6)]
    print(f"{d:5d} {lin[0]:7.2f} {lin[1]:9.2f} {lin[2]:9.2f}")
print(f"piso (d -> inf), rho = 0,3: {100 * s * sqrt(0.3):.2f}")

# Dois ativos: ação (DP 30%) e título (DP 10%), correlação 0,2
s1, s2, r = 0.30, 0.10, 0.2
w = (s2 ** 2 - r * s1 * s2) / (s1 ** 2 + s2 ** 2 - 2 * r * s1 * s2)
vmin = ((w * s1) ** 2 + ((1 - w) * s2) ** 2
        + 2 * w * (1 - w) * r * s1 * s2)
print(f"\nCarteira de variância mínima: w_acao = {w:.4f}")
print(f"DP mínimo = {100 * sqrt(vmin):.2f}% "
      f"(< {100 * s2:.0f}% do título)")

# Conferência por simulação (normais correlacionadas)
g = Gerador(2027)
z1, z2 = g.normal(50000), g.normal(50000)
x1 = s1 * z1
x2 = s2 * (r * z1 + sqrt(1 - r ** 2) * z2)
cart = w * x1 + (1 - w) * x2
print(f"DP simulado da carteira: {100 * cart.std():.2f}%")
