"""Cap. 13: Modelo de configuração e o paradoxo da amizade."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import math  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def graus_poisson(n, lam, g):
    d = []
    for u in g.unif(n):
        k, pk = 0, math.exp(-lam)
        f = pk
        while u > f:
            k += 1
            pk *= lam / k
            f += pk
        d.append(k)
    return d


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


n, R = 2000, 100
g = Gerador(2027)
for nome, d in [("Poisson(4)", graus_poisson(n, 4.0, g)),
                ("Pareto", graus_pareto(n, 100, g))]:
    if sum(d) % 2 == 1:
        d[0] += 1
    M = sum(d)
    b = [k * (k - 1) / 2 for k in d]
    nu = 2 * sum(b) / M
    el = sum(b) / (M - 1)
    em = (sum(b)**2 - sum(x * x for x in b)) / ((M - 1) * (M - 3))
    laco = mult = 0
    for r in range(R):
        ar = pareamento(d, g)
        cont = {}
        for a, c in ar:
            if a == c:
                laco += 1
            else:
                e = (min(a, c), max(a, c))
                cont[e] = cont.get(e, 0) + 1
        mult += sum(m * (m - 1) // 2 for m in cont.values())
        if r == 0:
            viz = [[] for _ in range(n)]
            for a, c in ar:
                viz[a].append(c)
                viz[c].append(a)
    menos = sum(1 for i in range(n) if d[i] > 0 and d[i] <
                sum(d[j] for j in viz[i]) / d[i])
    pos = sum(1 for k in d if k > 0)
    print(f"{nome}: n = {n}, grau máximo {max(d)}, nu = {nu:.3f}")
    print(f"  laços: média {laco / R:.3f}, exato {el:.3f},"
          f" nu/2 = {nu / 2:.3f}")
    print(f"  paralelas: média {mult / R:.2f}, exato {em:.2f},"
          f" nu^2/4 = {nu**2 / 4:.2f}")
    print(f"  grau médio {M / n:.3f}; de um vizinho"
          f" {sum(k * k for k in d) / M:.3f}")
    print(f"  com menos amigos que seus amigos (média):"
          f" {menos / pos:.3f}")
