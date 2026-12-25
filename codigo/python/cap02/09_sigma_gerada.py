"""Cap. 2: Sigma-álgebra gerada e a importância do pi-sistema."""
from fractions import Fraction as Fr
from itertools import combinations

omega = frozenset({1, 2, 3, 4})


def sigma(classe):
    """Fecha a classe por complemento e união (Omega finito)."""
    S = {frozenset(), omega} | {frozenset(c) for c in classe}
    while True:
        novos = {omega - a for a in S}
        novos |= {a | b for a, b in combinations(S, 2)}
        if novos <= S:
            return S
        S |= novos


def mostra(a):
    return "{" + ",".join(str(x) for x in sorted(a)) + "}"


C = [{1, 2}, {1, 3}]
S = sigma(C)
print(f"C = {mostra(C[0])}, {mostra(C[1])};  |sigma(C)| = {len(S)}")
eh_pi = frozenset({1, 2}) & frozenset({1, 3}) in map(frozenset, C)
print(f"C é pi-sistema? {'sim' if eh_pi else 'não'}")
P1 = {1: Fr(1, 4), 2: Fr(1, 4), 3: Fr(1, 4), 4: Fr(1, 4)}
P2 = {1: Fr(0), 2: Fr(1, 2), 3: Fr(1, 2), 4: Fr(0)}


def prob(P, a):
    return sum((P[x] for x in a), Fr(0))


for c in C:
    print(f"P1{mostra(c)} = {prob(P1, c)}, P2{mostra(c)} = "
          f"{prob(P2, c)}")
dif = sorted((mostra(a) for a in S if prob(P1, a) != prob(P2, a)),
             key=lambda s: (len(s), s))
print(f"eventos de sigma(C) em que P1 e P2 diferem: {len(dif)}")
print(" ".join(dif))
print(f"P1{{1}} = {prob(P1, {1})}, P2{{1}} = {prob(P2, {1})}: "
      "{1} na classe (pi-sistema) os separa")
