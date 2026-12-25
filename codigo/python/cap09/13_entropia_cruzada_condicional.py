"""Cap. 9: O que minimiza a entropia cruzada condicional."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# X em {0, 1} equiprovável; eta(x) = P(Y = 1 | X = x)
eta = np.array([0.2, 0.9])


def risco(q):  # E[-log q_Y(X)] exato
    return np.sum(0.5 * (-eta * np.log(q)
                         - (1 - eta) * np.log(1 - q)))


def acur(q):
    return np.sum(0.5 * np.where(q > 0.5, eta, 1 - eta))


def H(p):
    return -p * np.log(p) - (1 - p) * np.log(1 - p)


bayes = np.mean(H(eta))
print(f"Risco de Bayes E[H(eta(X))] = {bayes:.4f}")
mods = {"verdadeiro": eta, "constante": np.array([0.55, 0.55]),
        "superconfiante": np.array([0.05, 0.99])}
print("Modelo          q(0)  q(1)  entropia cruzada  E[KL]  acurácia")
for nm, q in mods.items():
    print(f"{nm:<14s} {q[0]:5.2f} {q[1]:5.2f} {risco(q):13.4f}"
          f" {risco(q) - bayes:9.4f} {acur(q):8.3f}")
g = Gerador(2027)
n = 5000
x = (g.unif(n) < 0.5).astype(int)
y = (g.unif(n) < eta[x]).astype(int)
qhat = [y[x == 0].mean(), y[x == 1].mean()]
print(f"\nMínimo empírico (frequências por x, n = {n}):")
print(f"  q(0) = {qhat[0]:.4f}, q(1) = {qhat[1]:.4f}")
