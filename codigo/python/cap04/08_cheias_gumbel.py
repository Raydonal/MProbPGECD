"""Cap. 4: Chuvas extremas: máximos anuais e o nível de retorno."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import math  # noqa: E402
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Chuva diária ~ Exp(média 8 mm); 365 dias por ano;
# 60 anos de registro
media, dias, anos, T = 8.0, 365, 60, 100
g = Gerador(2027)
chuva = -media * np.log(g.unif(dias * anos)).reshape(anos, dias)
M = chuva.max(axis=1)                       # máximos anuais
x_exato = -media * math.log(1 - (1 - 1 / T) ** (1 / dias))
x_gumbel = media * (math.log(dias) - math.log(-math.log(1 - 1 / T)))
print(f"Nível de 100 anos exato  (F^365)  = {x_exato:.2f} mm")
print(f"Nível de 100 anos Gumbel (aprox.) = {x_gumbel:.2f} mm")
print(f"Máximos anuais: média {M.mean():.2f}, "
      f"d.p. {M.std(ddof=1):.2f},"
      f" maior {M.max():.2f}")
beta = M.std(ddof=1) * math.sqrt(6) / math.pi   # momentos da Gumbel
mu = M.mean() - 0.5772156649 * beta
x_est = mu - beta * math.log(-math.log(1 - 1 / T))
print(f"Gumbel ajustada: mu = {mu:.2f}, beta = {beta:.2f}")
print(f"Nível de 100 anos estimado        = {x_est:.2f} mm")
print("Anos acima do nível exato: "
      f"{int(np.sum(M > x_exato))} de {anos}")
print(f"P(ao menos uma cheia de 100 anos em 30 anos) ="
      f" {1 - (1 - 1 / T) ** 30:.4f}")
