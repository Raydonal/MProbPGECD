"""Cap. 9: A urna de Pólya é um martingal."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Começa com 1 bola vermelha e 1 azul; a bola sorteada volta
# acompanhada de outra da mesma cor. M_t = fração de vermelhas.
g = Gerador(2027)
caminhos, passos = 2000, 500
verm = np.ones(caminhos)
total = 2.0
print(f"{caminhos} urnas")
for t in range(1, passos + 1):
    u = g.unif(caminhos)
    verm = verm + (u < verm / total)
    total += 1
    if t in (1, 10, 100, 500):
        M = verm / total
        print(f"t = {t:3d}: média de M_t = {M.mean():.4f}"
              f"  dp = {M.std():.4f}")
print("Distribuição de M_500 por faixas (limite: uniforme):")
cont = np.bincount(np.minimum(np.floor(5 * M), 4).astype(int),
                   minlength=5)
for j in range(5):
    print(f"  [{j / 5:.1f}, {(j + 1) / 5:.1f}): "
          f"{cont[j] / caminhos:.3f}")
