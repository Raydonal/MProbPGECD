"""Cap. 5: A lei de Zipf nas maiores cidades brasileiras."""
import sys
from math import log
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402

# População (milhares) das 20 cidades mais populosas, Censo 2022
# (IBGE), arredondada ao milhar
cid = ["Sao Paulo", "Rio de Janeiro", "Brasilia", "Fortaleza",
       "Salvador", "Belo Horizonte", "Manaus", "Curitiba", "Recife",
       "Goiania", "Porto Alegre", "Belem", "Guarulhos", "Campinas",
       "Sao Luis", "Maceio", "Campo Grande", "Sao Goncalo",
       "Teresina", "Joao Pessoa"]
pop = np.array([11452, 6211, 2817, 2429, 2418, 2316, 2064, 1774,
                1489, 1437, 1333, 1303, 1292, 1139, 1038, 958, 898,
                897, 866, 834])
rank = np.arange(1, 21)
print("posto  cidade           pop (mil)  pop x posto")
for i in [0, 1, 2, 4, 9, 19]:
    print(f"{rank[i]:5d}  {cid[i]:15s} {pop[i]:10d} "
          f"{pop[i] * rank[i]:12d}")

# Regressão posto-tamanho: log(posto) = c - alfa log(pop)
xl, yl = np.log(pop), np.log(rank)
b = ((xl - xl.mean()) * (yl - yl.mean())).sum() / \
    ((xl - xl.mean())**2).sum()
print(f"\ninclinacao posto-tamanho: alfa = {-b:.3f}")
# Estimador de Hill com as k = 19 maiores acima da 20a
k = 19
hill = k / np.log(pop[:k] / pop[k]).sum()
print(f"estimador de Hill (k = 19): alfa = {hill:.3f}")
# Regra 80/20: fração p do topo detém p^(1 - 1/alfa) do total
a8020 = 1 / (1 - log(0.8) / log(0.2))
print(f"\nalfa da regra 80/20 = {a8020:.3f}")
for a in [1.16, 1.5, 2.5]:
    print(f"alfa = {a}: os 20% maiores detem "
          f"{100 * 0.2**(1 - 1 / a):.1f}% do total")
