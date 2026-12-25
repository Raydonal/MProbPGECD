"""Cap. 8: A extinção dos sobrenomes segundo os dados de Lotka."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

p0, c = 0.4825, 0.5893           # ajuste de Lotka (EUA, 1920)
b = (1 - p0) * (1 - c)           # normaliza: soma das p_k = 1


def G(s):
    return p0 + b * s / (1 - c * s)


m = (1 - p0) / (1 - c)
print(f"b = {b:.4f}, média de filhos m = {m:.4f}")
print("Iteração q_n = G(q_{n-1}) = P(extinto até a geração n)")
q, marcos = 0.0, [1, 2, 3, 5, 10, 20, 50, 100]
for n in range(1, 101):
    q = G(q)
    if n in marcos:
        print(f"  n = {n:3d}   q_n = {q:.4f}")
print(f"Raiz exata q = p0/c = {p0 / c:.4f}")
for k in [1, 3, 10]:
    print(f"P(sobrenome sobrevive | {k:2d} fundadores) ="
          f" {1 - (p0 / c) ** k:.4f}")

# Simulação: R linhagens, até 30 gerações (Z > 200 = sobrevive)
g = Gerador(2027)
R, ger, teto = 4000, 30, 200
extinto_em = np.full(R, ger + 1)
for r in range(R):
    z = 1
    for n in range(1, ger + 1):
        u = g.unif(z)
        v = (1 - u) / (1 - p0)
        k = np.where(u < p0, 0,
                     1 + np.floor(np.log(np.minimum(v, 1.0))
                                  / np.log(c)))
        z = int(k.sum())
        if z == 0:
            extinto_em[r] = n
            break
        if z > teto:
            break
qn = [0.0]
for n in range(1, ger + 1):
    qn.append(G(qn[-1]))
print(f"\nSimulação de {R} linhagens (gerador portátil)")
for n in [1, 5, 10, 30]:
    print(f"  extintas até a geração {n:2d}:"
          f" {np.mean(extinto_em <= n):.4f}  (teoria {qn[n]:.4f})")
