"""Cap. 9: O problema dos dois envelopes."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Menor quantia A ~ Exp(média 100); envelopes com A e 2A.
g = Gerador(2027)
R = 100000
u = g.unif(3 * R).reshape(R, 3)
A = -100 * np.log(u[:, 0])
obs = np.where(u[:, 1] < 0.5, 2 * A, A)
outro = 3 * A - obs
lim = 400 * np.log(2)
T = -100 * np.log(u[:, 2])
print(f"{R} jogos; limiar ótimo = {lim:.1f}")
print("Ganho médio de cada estratégia:")
print(f"  nunca trocar         : {obs.mean():7.2f}")
print(f"  sempre trocar        : {outro.mean():7.2f}")
print(f"  trocar se x < {lim:.1f}  : "
      f"{np.where(obs < lim, outro, obs).mean():7.2f}")
print(f"  limiar aleatório     : "
      f"{np.where(obs < T, outro, obs).mean():7.2f}")
print("Razão média outro/observado por faixa de x (ingênuo: 1,25):")
cortes = [0, 50, 100, 200, 400, np.inf]
rot = ["[  0,  50)", "[ 50, 100)", "[100, 200)", "[200, 400)",
       "[400, inf)"]
for j in range(5):
    s = (obs >= cortes[j]) & (obs < cortes[j + 1])
    print(f"  x em {rot[j]}: {np.mean(outro[s] / obs[s]):.3f}"
          f"  (n = {np.sum(s)})")
print(f"Global: E[outro - obs] = {np.mean(outro - obs):.3f}")
