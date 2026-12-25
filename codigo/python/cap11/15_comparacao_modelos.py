"""Cap. 11: Comparar dois classificadores no mesmo teste."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.stats import norm, binom  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Lei conjunta dos acertos (C_A, C_B): p11, p10, p01, p00
p11, p10, p01, p00 = 0.82, 0.06, 0.03, 0.09
aA, aB = p11 + p10, p11 + p01
delta, q = p10 - p01, p10 + p01
n = 2000
z = norm.ppf(0.975)
print(f"Acuracias: A = {aA:.2f}, B = {aB:.2f}, Delta = {delta:.2f}")
print(f"Discordancia q = p10 + p01 = {q:.2f}")
vD = q - delta ** 2
vI = aA * (1 - aA) + aB * (1 - aB)
print(f"Var(D) pareada = {vD:.4f};  soma das variancias = {vI:.4f}")


def sorteia(g, m):
    u = g.unif(m)
    c = np.searchsorted(np.cumsum([p11, p10, p01]), u, side="right")
    return [int(np.sum(c == k)) for k in range(4)]


g = Gerador(2027)
n11, n10, n01, n00 = sorteia(g, n)
print(f"\nUm conjunto de teste com n = {n}:")
print(f"n11 = {n11}, n10 = {n10}, n01 = {n01}, n00 = {n00}")
hA, hB = (n11 + n10) / n, (n11 + n01) / n
for nome, h in (("A", hA), ("B", hB)):
    e = z * np.sqrt(h * (1 - h) / n)
    print(f"acuracia {nome} = {h:.4f}, IC 95%: "
          f"[{h - e:.4f}; {h + e:.4f}]")
dh = hA - hB
epI = np.sqrt((hA * (1 - hA) + hB * (1 - hB)) / n)
epP = np.sqrt(((n10 + n01) / n - dh ** 2) / n)
print(f"diferenca = {dh:.4f}")
print(f"EP ingenuo (independencia) = {epI:.4f}, IC: "
      f"[{dh - z * epI:.4f}; {dh + z * epI:.4f}]")
print(f"EP pareado                 = {epP:.4f}, IC: "
      f"[{dh - z * epP:.4f}; {dh + z * epP:.4f}]")
zm = (n10 - n01) / np.sqrt(n10 + n01)
pz = 2 * norm.sf(abs(zm))
m = n10 + n01
pex = min(1.0, 2 * binom.sf(max(n10, n01) - 1, m, 0.5))
print(f"McNemar: Z = {zm:.3f}, p (normal) = {pz:.4f}, "
      f"p (exato) = {pex:.4f}")

# Cobertura dos dois intervalos em R conjuntos de teste
R = 1000
cobI = cobP = 0
for r in range(R):
    a, b, c, d = sorteia(g, n)
    xA, xB = (a + b) / n, (a + c) / n
    df = xA - xB
    eI = np.sqrt((xA * (1 - xA) + xB * (1 - xB)) / n)
    eP = np.sqrt(((b + c) / n - df ** 2) / n)
    cobI += abs(df - delta) <= z * eI
    cobP += abs(df - delta) <= z * eP
print(f"\nCobertura em {R} conjuntos: ingenuo = {cobI / R:.3f}, "
      f"pareado = {cobP / R:.3f}")

# Tamanho do conjunto de teste para poder de 80%
zb = norm.ppf(0.80)
nP = ((z * np.sqrt(q) + zb * np.sqrt(vD)) / delta) ** 2
pb = (aA + aB) / 2
nI = ((z * np.sqrt(2 * pb * (1 - pb)) + zb * np.sqrt(vI))
      / delta) ** 2
print("\nn para poder 80% (pareado, McNemar)     =",
      int(np.ceil(nP)))
print(f"n por conjunto (dois conjuntos indep.)  = {int(np.ceil(nI))}")
pod = norm.sf((z * np.sqrt(q) - np.sqrt(n) * delta) / np.sqrt(vD))
print(f"poder do McNemar com n = {n}: {pod:.3f}")
nmar = z ** 2 * aA * (1 - aA) / 0.01 ** 2
print("n para margem de 1 ponto na acuracia de A =",
      int(np.ceil(nmar)))
# Diferenca de 1 ponto com a mesma discordancia
d1 = 0.01
n1 = ((z * np.sqrt(q) + zb * np.sqrt(q - d1 ** 2)) / d1) ** 2
print(f"n (pareado) para Delta = {d1:.2f} e q = {q:.2f}: "
      f"{int(np.ceil(n1))}")
