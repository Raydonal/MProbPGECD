"""Cap. 9: Prêmio de seguro por idade e por credibilidade."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def poisson(u, lam):
    """Poisson por inversão (lam escalar ou do tamanho de u)."""
    lam = np.broadcast_to(np.asarray(lam, float), u.shape)
    p = np.exp(-lam)
    F = p.copy()
    N = np.zeros(u.shape, dtype=int)
    for k in range(1, 200):
        ativo = u > F
        if not ativo.any():
            break
        N = N + ativo
        p = p * lam / k
        F = F + p
    return N


# Classes de idade (jovem, adulto, sênior) com pesos .2, .5, .3.
# Risco individual Theta | classe ~ Gama(2, beta), sinistros por
# ano N_t | Theta ~ Poi(Theta); custo médio de um sinistro R$ 10 mil.
g = Gerador(2027)
M, alfa, custo = 30000, 2.0, 10000
betas = np.array([10.0, 20.0, 16.0])
nomes = ["jovem ", "adulto", "sênior"]
uc = g.unif(M)
cls = (uc >= 0.2).astype(int) + (uc >= 0.7).astype(int)
beta = betas[cls]
ug = g.unif(2 * M).reshape(M, 2)
theta = (-np.log(ug[:, 0]) - np.log(ug[:, 1])) / beta
N = poisson(g.unif(4 * M).reshape(M, 4), theta[:, None])

print(f"{M} motoristas; prêmio puro = R$ 10 mil x E[N]")
print("classe   prop.  E[N|classe] sim.  teoria  prêmio teórico")
for j in range(3):
    s = cls == j
    print(f"{nomes[j]} {np.mean(s):6.3f} {N[s].mean():17.4f}"
          f" {alfa / betas[j]:7.4f} {custo * alfa / betas[j]:9.0f}")
mc = alfa / betas[cls]
vb = np.mean((mc - mc.mean())**2)
vt = np.mean((theta - theta.mean())**2)
print(f"Fração da var. do risco explicada pela idade: {vb / vt:.3f}")

S3 = N[:, :3].sum(axis=1)
prev = {"média geral": np.full(M, N[:, 3].mean()),
        "média da classe": mc,
        "só o histórico": S3 / 3,
        "credibilidade": (alfa + S3) / (beta + 3)}
print("EQM da previsão de N_4 (x 1000):")
for nome, p in prev.items():
    print(f"  {nome:16s}: {1000 * np.mean((N[:, 3] - p)**2):.2f}")
print("Jovens, por total de sinistros em 3 anos:")
print("  S3  motoristas  E[N_4|S3] sim.  credib.  prêmio")
jov = cls == 0
for s in range(3):
    sel = jov & (S3 == s)
    cr = (alfa + s) / (10 + 3)
    print(f"{s:4d} {np.sum(sel):11d} {N[sel, 3].mean():15.4f}"
          f" {cr:8.4f} {custo * cr:7.0f}")
