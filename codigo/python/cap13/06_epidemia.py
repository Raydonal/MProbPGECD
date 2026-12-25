"""Cap. 13: Epidemias como percolação: limiar e vacinação."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import math  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def gnp(n, p, g):
    """G(n, p) por saltos geométricos (Batagelj-Brandes)."""
    arestas = []
    lp = math.log(1 - p)
    v, w = 1, -1
    while v < n:
        w += 1 + math.floor(math.log(g.unif(1)[0]) / lp)
        while w >= v and v < n:
            w -= v
            v += 1
        if v < n:
            arestas.append((v, w))
    return arestas



def componentes(n, ar):
    """Tamanhos das componentes (união-busca)."""
    pai = list(range(n))

    def raiz(x):
        while pai[x] != x:
            pai[x] = pai[pai[x]]
            x = pai[x]
        return x
    for a, b in ar:
        ra, rb = raiz(a), raiz(b)
        if ra != rb:
            pai[ra] = rb
    tam = {}
    for x in range(n):
        r = raiz(x)
        tam[r] = tam.get(r, 0) + 1
    return sorted(tam.values(), reverse=True)


def rho(c):
    """Maior solução de r = 1 - exp(-c r) (sobrevivência do GW)."""
    if c <= 1:
        return 0.0
    r = 1.0
    for _ in range(2000):
        r = 1 - math.exp(-c * r)
    return r

def graus_pareto(n, kmax, g):
    """Cauda P(D >= k) ~ k^(-1,5), truncada em kmax."""
    return [min(math.floor(1.5 * u**(-2 / 3)), kmax)
            for u in g.unif(n)]


def pareamento(d, g):
    """Pareamento uniforme das semiarestas (Fisher-Yates)."""
    s = [i for i, k in enumerate(d) for _ in range(k)]
    for i in range(len(s) - 1, 0, -1):
        j = math.floor(g.unif(1)[0] * (i + 1))
        s[i], s[j] = s[j], s[i]
    return [(s[2 * k], s[2 * k + 1]) for k in range(len(s) // 2)]




def percolar(n, ar, T, g):
    """Mantém cada aresta com probabilidade T; fração do maior."""
    u = g.unif(len(ar))
    return componentes(n, [e for e, x in zip(ar, u) if x < T])[0] / n


n, R = 5000, 5
g = Gerador(2027)
c = 4.0
er = gnp(n, c / n, g)
d = graus_pareto(n, 100, g)
if sum(d) % 2 == 1:
    d[0] += 1
cm = [(a, b) for a, b in pareamento(d, g) if a != b]
nu = sum(k * (k - 1) for k in d) / sum(d)
print(f"n = {n}; ER com c = {c:g}: limiar T = 1/c = {1 / c:.3f}")
print(f"Configuração (Pareto): grau médio {sum(d) / n:.3f},"
      f" nu = {nu:.3f},")
print(f"  limiar T = 1/nu = {1 / nu:.3f}")
print(f"{'T':>5} {'ER sim.':>8} {'rho(cT)':>8} {'config.':>8}")
for T in [0.05, 0.1, 0.2, 0.25, 0.3, 0.4, 0.5]:
    s1 = sum(percolar(n, er, T, g) for _ in range(R)) / R
    s2 = sum(percolar(n, cm, T, g) for _ in range(R)) / R
    print(f"{T:5.2f} {s1:8.4f} {rho(c * T):8.4f} {s2:8.4f}")
# vacinação de 20% na rede de configuração, T = 0,5
viz = [[] for _ in range(n)]
for a, b in cm:
    viz[a].append(b)
    viz[b].append(a)
alvo = n // 5
aleat = set()
while len(aleat) < alvo:
    aleat.add(math.floor(g.unif(1)[0] * n))
conh = set()
while len(conh) < alvo:
    v = math.floor(g.unif(1)[0] * n)
    if viz[v]:
        conh.add(viz[v][math.floor(g.unif(1)[0] * len(viz[v]))])
print(f"Vacinação de {alvo} pessoas (20%), T = 0,5, rede config.:")
for nome, vac in [("nenhuma", set()), ("aleatória", aleat),
                  ("de conhecidos", conh)]:
    rest = [(a, b) for a, b in cm if a not in vac and b not in vac]
    s = sum(percolar(n, rest, 0.5, g) for _ in range(R)) / R
    gv = sum(d[v] for v in vac) / max(len(vac), 1)
    print(f"  {nome:>13}: grau médio dos vacinados {gv:6.2f},"
          f" surto {s:.4f}")
