"""Cap. 10: A maldição do vencedor num placar de modelos."""
import sys
from math import log, sqrt
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# K modelos, todos com acurácia verdadeira 0,7, avaliados em
# conjuntos de teste independentes de n questões; reporta-se o maior.
K, n, mu, R = 20, 500, 0.7, 500
g = Gerador(2027)
mx = np.zeros(R)
for r in range(R):
    s = [np.mean(g.unif(n) < mu) for k in range(K)]
    mx[r] = max(s)
print(f"K = {K} modelos, n = {n}, acurácia verdadeira {mu:.1f}")
print(f"Média do maior escore: {mx.mean():.4f}"
      f" (viés {mx.mean() - mu:.4f})")
print(f"Cota sqrt(log K / (2n)) para o viés:"
      f" {sqrt(log(K) / (2 * n)):.4f}")
print(f"Frequência de max > {mu + 0.03:.2f}:"
      f" {np.mean(mx > mu + 0.03):.3f}")
d = 0.05
print(f"Raio uniforme (delta = {d:.2f}):"
      f" {sqrt(log(2 * K / d) / (2 * n)):.4f}; um modelo:"
      f" {sqrt(log(2 / d) / (2 * n)):.4f}")
