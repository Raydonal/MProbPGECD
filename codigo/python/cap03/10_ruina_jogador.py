"""Cap. 3: A ruína do jogador na roleta."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402



def p_vitoria(i, N, p):
    if p == 0.5:
        return i / N
    rho = (1 - p) / p
    return (1 - rho ** i) / (1 - rho ** N)


def duracao(i, N, p):
    if p == 0.5:
        return i * (N - i)
    q = 1 - p
    return i / (q - p) - N / (q - p) * p_vitoria(i, N, p)


p = 18 / 37
print(f"Roleta europeia, aposta no vermelho: p = {p:.4f}")
for i, N in [(10, 20), (50, 100), (100, 200)]:
    print(f"i = {i:3d}, N = {N:3d}: P(atingir N) = "
          f"{p_vitoria(i, N, p):.4f}, duração média = "
          f"{duracao(i, N, p):.1f}")
print(f"Jogo justo, i = 10, N = 20: {p_vitoria(10, 20, 0.5):.4f}")

g = Gerador(2027)
R, i0, N = 5000, 10, 20
vit = 0
passos = 0
for _ in range(R):
    x = i0
    while 0 < x < N:
        x += 1 if g.unif(1)[0] < p else -1
        passos += 1
    vit += x == N
print(f"\nSimulação ({R} jogos, i = {i0}, N = {N}):")
print(f"P(atingir N) = {vit / R:.4f}, "
      f"duração média = {passos / R:.1f}")
