"""Cap. 12: PageRank de uma pequena web de seis páginas."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
import pandas as pd  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

pag = ["A", "B", "C", "D", "E", "F"]
links = {"A": ["B", "C"], "B": ["C", "E"], "C": ["A"],
         "D": ["A", "C", "E"], "E": ["D", "F"], "F": []}
N, alfa = len(pag), 0.85
P = np.zeros((N, N))
for i, a in enumerate(pag):
    if not links[a]:
        P[i, :] = 1 / N                          # página sem saída
    for b in links[a]:
        P[i, pag.index(b)] = 1 / len(links[a])
G = alfa * P + (1 - alfa) / N                    # matriz do Google
p = np.full(N, 1 / N)
it = 0
while True:
    novo = p @ G
    it += 1
    if np.abs(novo - p).sum() < 1e-10:
        break
    p = novo
p = novo
print("Método da potência: convergiu em", it, "iterações")
entrada = [sum(b in links[a] for a in pag) for b in pag]
tab = pd.DataFrame({"pagina": pag, "links_recebidos": entrada,
                    "PageRank": np.round(p, 4)})
print(tab.iloc[np.argsort(-p, kind="stable")].to_string(index=False))
# O surfista aleatório: 100000 cliques
g = Gerador(2027)
n = 100000
u = g.unif(2 * n).reshape(n, 2)
x = 0
visitas = np.zeros(N, dtype=int)
for t in range(n):
    saida = links[pag[x]]
    if u[t, 0] < alfa and saida:
        x = pag.index(saida[int(u[t, 1] * len(saida))])
    else:
        x = int(u[t, 1] * N)
    visitas[x] += 1
print("\nFrequência de visitas do surfista aleatório:")
print(pd.Series(np.round(visitas / n, 4), index=pag).to_string())
