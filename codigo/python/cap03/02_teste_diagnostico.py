"""Cap. 3: Teste diagnóstico, prevalência e valor preditivo."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

sens, espec = 0.80, 0.99
print(f"Sensibilidade = {sens}, especificidade = {espec}")
print(f"Razão de verossimilhança positiva = {sens / (1 - espec):.0f}")
print(f"Razão de verossimilhança negativa = {(1 - sens) / espec:.4f}")
print("\nprevalência   P(+)     VPP      VPN")
for pi in (0.001, 0.01, 0.05, 0.10, 0.30):
    ppos = sens * pi + (1 - espec) * (1 - pi)
    vpp = sens * pi / ppos
    vpn = espec * (1 - pi) / (1 - ppos)
    print(f"{pi:9.3f}  {ppos:7.4f}  {vpp:7.4f}  {vpn:7.4f}")

# Dois testes positivos, condicionalmente independentes dado o estado
pi = 0.01
chance = pi / (1 - pi)
for k in (1, 2, 3):
    chance *= sens / (1 - espec)
    print(f"Após {k} positivo(s): P(doente) = "
          f"{chance / (1 + chance):.4f}")

# Frequências naturais: 100000 pessoas simuladas, prevalência 1%
g = Gerador(2027)
n = 100000
u = g.unif(2 * n).reshape(n, 2)
doente = u[:, 0] < pi
pos = np.where(doente, u[:, 1] < sens, u[:, 1] < 1 - espec)
print(f"\nSimulação de {n} pessoas (prevalência 1%)")
print(f"doentes = {doente.sum()}, positivos = {pos.sum()}")
print(f"doentes entre os positivos = {(doente & pos).sum()}")
print(f"VPP simulado = {(doente & pos).sum() / pos.sum():.4f}")
