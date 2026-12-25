"""Cap. 6: Leilões de primeiro e segundo preço."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

n, R = 5, 100000
g = Gerador(2027)
v = np.sort(g.unif(n * R).reshape(R, n), axis=1)
seg = v[:, n - 2]                 # 2o maior valor: preço pago
pri = (n - 1) / n * v[:, n - 1]   # lance de equilíbrio do vencedor
print(f"{n} licitantes com valores U(0,1) independentes")
print("                    receita média   variância")
print(f"  segundo preço:      {seg.mean():.4f}        "
      f"{seg.var():.4f}")
print(f"  primeiro preço:     {pri.mean():.4f}        "
      f"{pri.var():.4f}")
print(f"  teoria (média):     {(n - 1) / (n + 1):.4f}")
vs = 2 * (n - 1) / ((n + 1) ** 2 * (n + 2))
vp = ((n - 1) / n) ** 2 * n / ((n + 1) ** 2 * (n + 2))
print(f"  teoria (var.):      2o preço {vs:.4f}, 1o preço {vp:.4f}")
print(f"  P(receita 2o preço < 0,5) = {np.mean(seg < 0.5):.4f}")
print(f"  P(receita 1o preço < 0,5) = {np.mean(pri < 0.5):.4f}")
