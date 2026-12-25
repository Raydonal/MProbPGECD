"""Cap. 2: Informação como sigma-álgebra: o que o investidor sabe."""
import itertools

# Três pregões; cada um sobe (S) ou desce (D). F_t é gerada pelos t
# primeiros movimentos: seus átomos fixam o prefixo de tamanho t.
T = 3
omega = ["".join(w) for w in itertools.product("SD", repeat=T)]


def atomos(t):
    grupos = {}
    for w in omega:
        grupos.setdefault(w[:t], []).append(w)
    return list(grupos.values())


def mensuravel(evento, t):
    # evento pertence a F_t sse é união de átomos de F_t
    return all(set(a) <= evento or not set(a) & evento
               for a in atomos(t))


eventos = {
    "S1: subiu no 1o pregão": {w for w in omega if w[0] == "S"},
    "P2: preço em t=2 > inicial": {w for w in omega
                                   if w[:2].count("S") == 2},
    "A: preço em t=3 > inicial": {w for w in omega
                                  if w.count("S") >= 2},
    "U: último movimento é S": {w for w in omega if w[2] == "S"},
}
print("t  átomos  #eventos em F_t")
for t in range(T + 1):
    na = len(atomos(t))
    print(f"{t}  {na:6d}  {2 ** na:15d}")
print("\nevento                        F_0 F_1 F_2 F_3")
for nome, ev in eventos.items():
    marca = ["sim" if mensuravel(ev, t) else "não"
             for t in range(T + 1)]
    print(f"{nome:28s} " + " ".join(f"{m:>3s}" for m in marca))
print("\nátomos de F_2: " + "  ".join(
    "{" + ",".join(a) + "}" for a in atomos(2)))
