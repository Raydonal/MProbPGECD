"""Cap. 14: Modelos de aumento: a quem oferecer o cupom?"""
# Quatro segmentos; tau(x) = P(Y(1)=1|x) - P(Y(0)=1|x). Compara a
# política do modelo de resposta com a ótima, com custo c.
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

nomes = ["certos", "persuadiveis", "perdidos", "nao perturbe"]
w = np.array([0.25, 0.25, 0.25, 0.25])
p0 = np.array([0.60, 0.10, 0.02, 0.40])
p1 = np.array([0.62, 0.30, 0.03, 0.32])
tau = p1 - p0
c = 0.05
print("segmento       P(Y(0)=1)  P(Y(1)=1)  tau(x)")
for k in range(4):
    print(f"{nomes[k]:13s}  {p0[k]:9.2f}  {p1[k]:9.2f}  "
          f"{tau[k]:+.2f}")
print(f"ATE = {np.sum(w * tau):.4f}")


def ganho(S):                    # ganho sobre não tratar ninguém
    return sum(w[k] * (tau[k] - c) for k in S)


resp = list(np.argsort(-p1))
upl = [k for k in range(4) if tau[k] > c]
print(f"\nCusto do cupom c = {c:.2f}. Ganho por cliente:")
print(f"todos                      : {ganho(range(4)):+.4f}")
print(f"2 melhores pela resposta   : {ganho(resp[:2]):+.4f}"
      f"  ({', '.join(nomes[k] for k in resp[:2])})")
print(f"tau(x) > c (aumento)       : {ganho(upl):+.4f}"
      f"  ({', '.join(nomes[k] for k in upl)})")

# Teste A/B com n clientes, e = 1/2
g = Gerador(2027)
n = 20000
u = g.unif(3 * n).reshape(n, 3)
x = np.searchsorted(np.cumsum(w)[:-1], u[:, 0], side="right")
t = (u[:, 1] < 0.5).astype(float)
y = (u[:, 2] < np.where(t == 1, p1[x], p0[x])).astype(float)
ys = y * (t - 0.5) / 0.25                    # resultado transformado
print(f"\nTeste A/B, n = {n}: estimativas de tau(x)")
print("segmento       dif. medias (EP)    transformado   verdade")
for k in range(4):
    a = y[(x == k) & (t == 1)]
    b = y[(x == k) & (t == 0)]
    d = a.mean() - b.mean()
    ep = np.sqrt(a.var() / len(a) + b.var() / len(b))
    print(f"{nomes[k]:13s}  {d:+.4f} ({ep:.4f})"
          f"     {ys[x == k].mean():+.4f}       {tau[k]:+.2f}")
