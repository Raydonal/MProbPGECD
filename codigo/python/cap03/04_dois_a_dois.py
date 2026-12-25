"""Cap. 3: Independência dois a dois sem independência mútua."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

from itertools import product  # noqa: E402

# Duas moedas honestas; C = "as duas moedas coincidem"
om = list(product([0, 1], repeat=2))
A = {w for w in om if w[0] == 1}
B = {w for w in om if w[1] == 1}
C = {w for w in om if w[0] == w[1]}
P = lambda E: len(E) / 4  # noqa: E731
print("Cálculo exato")
print(f"P(A)=P(B)=P(C) = {P(A)}, {P(B)}, {P(C)}")
print(f"P(AB) = {P(A & B)}, P(AC) = {P(A & C)}, P(BC) = {P(B & C)}")
print(f"P(ABC) = {P(A & B & C)}  x  P(A)P(B)P(C) = {P(A)*P(B)*P(C)}")

g = Gerador(2027)
R = 40000
m = (g.unif(2 * R) < 0.5).reshape(R, 2)
a, b = m[:, 0], m[:, 1]
c = a == b
f = lambda x: x.mean()  # noqa: E731
print(f"\nSimulação com {R} pares de lançamentos")
print(f"f(A) = {f(a):.4f}, f(B) = {f(b):.4f}, f(C) = {f(c):.4f}")
print(f"f(AB) = {f(a & b):.4f}, f(AC) = {f(a & c):.4f}, "
      f"f(BC) = {f(b & c):.4f}")
print(f"f(ABC) = {f(a & b & c):.4f}")
print(f"f(C | A e B) = {c[a & b].mean():.4f}")
