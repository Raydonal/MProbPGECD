"""Cap. 7: Entropia cruzada, perplexidade e máxima verossimilhança."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

q = np.array([1 / 2, 1 / 4, 1 / 8, 1 / 8])  # símbolos a, b, c, d
modelos = {"uniforme": np.full(4, 1 / 4),
           "outro": np.array([0.4, 0.3, 0.2, 0.1]),
           "verdadeiro": q}
H = -np.sum(q * np.log(q))
print(f"Entropia H(q) = {H:.4f} nats = {H / np.log(2):.4f} bits;"
      f" exp(H) = {np.exp(H):.4f}")
print("Modelo       H(q,p)   KL(q||p)  perplexidade")
for nm, p in modelos.items():
    ce = -np.sum(q * np.log(p))
    print(f"{nm:<11s} {ce:7.4f} {ce - H:9.4f} {np.exp(ce):12.4f}")
g = Gerador(2027)


def sorteia(n):
    return np.searchsorted(np.cumsum(q), g.unif(n), side="right")


treino = sorteia(1000)
teste = sorteia(1000)
freq = np.bincount(treino, minlength=4) / 1000
print("\nFrequências no treino (n = 1000): "
      + " ".join(f"{f:.3f}" for f in freq))
modelos["emv"] = freq


def ce_emp(p, x):
    return -np.mean(np.log(p[x]))


print("Entropia cruzada empírica   treino    teste  (perplexidade)")
for nm, p in modelos.items():
    a, b = ce_emp(p, treino), ce_emp(p, teste)
    print(f"{nm:<11s} {a:21.4f} {b:8.4f}  ({np.exp(b):.4f})")
