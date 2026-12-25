"""Cap. 5: Quantos gols terá a próxima partida do Bahia?"""
import sys
from math import exp
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def fp_poisson(lam, kmax):
    f = np.empty(kmax + 1)
    f[0] = exp(-lam)
    for k in range(1, kmax + 1):
        f[k] = f[k - 1] * lam / k
    return f


# Parte 1: modelo de Poisson para o jogo (taxas ilustrativas)
lc, lf = 1.5, 1.0            # gols esperados: Bahia (casa), visitante
pc, pf = fp_poisson(lc, 30), fp_poisson(lf, 30)
tot = fp_poisson(lc + lf, 30)
print("Total de gols ~ Poi(2,5)")
for k in range(7):
    print(f"P(total = {k}) = {tot[k]:.4f}")
print(f"P(total >= 3) = {1 - tot[:3].sum():.4f}")
placar = np.outer(pc, pf)                 # P(Bahia = i, visit. = j)
vit = np.tril(placar, -1).sum()
emp = np.trace(placar)
print(f"\nP(vitoria) = {vit:.4f}  P(empate) = {emp:.4f}  "
      f"P(derrota) = {1 - vit - emp:.4f}")
mx = placar.max()
for i in range(6):
    for j in range(6):
        if placar[i, j] > mx - 1e-12:
            print(f"placar mais provavel: {i} x {j} "
                  f"(prob. {placar[i, j]:.4f})")

# Parte 2: por que Poisson? Uma temporada de 380 jogos em que
# cada gol nasce de finalizações (eventos raros e heterogêneos)
g = Gerador(2027)
gols = np.zeros(380, dtype=int)
somap2 = np.zeros(380)
for jogo in range(380):
    for time in range(2):
        nch = 8 + int(np.floor(10 * g.unif(1)[0]))   # 8 a 17 chutes
        q = 0.02 + 0.24 * g.unif(nch)**2              # qualidade
        gols[jogo] += int((g.unif(nch) < q).sum())
        somap2[jogo] += (q**2).sum()
m = gols.mean()
print(f"\nTemporada simulada: 380 jogos, media = {m:.3f}, "
      f"var = {gols.var(ddof=1):.3f}")
f = fp_poisson(m, 7)
print("  k  jogos  esperado Poi")
for k in range(7):
    print(f"{k:3d} {np.sum(gols == k):6d} {380 * f[k]:9.1f}")
print(f"7+ {np.sum(gols >= 7):6d} {380 * (1 - f[:7].sum()):9.1f}")
print(f"cota de Le Cam media por jogo (soma p_i^2) = "
      f"{somap2.mean():.3f}")
