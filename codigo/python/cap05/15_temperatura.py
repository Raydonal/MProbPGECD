"""Cap. 5: Softmax, temperatura e entropia."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402

p = np.array([0.50, 0.20, 0.15, 0.10, 0.05])
z = np.log(p)            # logitos (definidos a menos de constante)


def softmax(z, T):
    a = z / T
    e = np.exp(a - a.max())
    return e / e.sum()


def entropia(q):
    q = q[q > 0]
    return -np.sum(q * np.log(q))


print("Logitos z = log p, p = (0,50; 0,20; 0,15; 0,10; 0,05)")
print("  tau     p1     p2     p3     p4     p5   H (nats)")
for T in [0.1, 0.25, 0.5, 1.0, 2.0, 4.0, 100.0]:
    q = softmax(z, T)
    print(f"{T:5.2f} " + " ".join(f"{v:6.4f}" for v in q)
          + f" {entropia(q):8.4f}")
print(f"limites: H -> 0 (tau -> 0), H -> ln 5 = {np.log(5):.4f}")

print("\nNúcleo com rho = 0,75 depois da temperatura")
for T in [0.5, 1.0, 2.0]:
    q = softmax(z, T)
    F = np.cumsum(q)
    k = int(np.argmax(F >= 0.75)) + 1
    print(f"tau = {T:3.1f}: k* = {k},"
          f" massa do núcleo = {F[k - 1]:.4f}")
