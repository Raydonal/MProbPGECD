"""Cap. 8: Gradiente e hessiana da entropia cruzada com softmax."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402

u = np.array([2.0, 1.0, 0.0, -1.0])
y = 2  # índice 1, ..., 4 como no texto


def A(u):
    return np.log(np.sum(np.exp(u)))  # log-soma-exp


def perda(u):
    return A(u) - u[y - 1]


def linha(v):
    return " ".join(f"{x:.4f}" for x in v)


p = np.exp(u - A(u))
print(f"p = softmax(u) = {linha(p)}")
print(f"perda = -log p_y = {perda(u):.4f} (y = {y})")
ey = (np.arange(1, 5) == y).astype(float)
print(f"gradiente p - e_y = {linha(p - ey)}")
h = 1e-6
num = [(perda(u + h * e) - perda(u - h * e)) / (2 * h)
       for e in np.eye(4)]
print(f"diferenças finitas  = {linha(num)}")
Hs = np.diag(p) - np.outer(p, p)
ev = np.sort(np.linalg.eigvalsh(Hs))
ev[np.abs(ev) < 1e-12] = 0.0
print(f"autovalores de diag(p) - p p' = {linha(ev)}")
print(f"Hessiana vezes (1,1,1,1): {linha(np.abs(Hs @ np.ones(4)))}")
