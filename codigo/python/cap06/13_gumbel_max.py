"""Cap. 6: Softmax com temperatura e o truque de Gumbel-max."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

u = np.array([2.0, 1.0, 0.0, -1.0])  # logitos de quatro símbolos


def softmax(u, tau):
    e = np.exp(u / tau)
    return e / e.sum()


def linha(v):
    return " ".join(f"{x:.4f}" for x in v)


print("Probabilidades softmax(u / tau), u = (2, 1, 0, -1)")
taus = [0.5, 1.0, 2.0]
for tau in taus:
    print(f"  tau = {tau:.1f}: {linha(softmax(u, tau))}")
g = Gerador(2027)
n, k = 100000, len(u)
cont = np.zeros((3, k))
for r in range(n):
    gum = -np.log(-np.log(g.unif(k)))  # quatro Gumbel padrão
    for j, tau in enumerate(taus):
        cont[j, np.argmax(u / tau + gum)] += 1
print(f"\nFrequências do argmax de u/tau + G ({n} sorteios)")
for j, tau in enumerate(taus):
    print(f"  tau = {tau:.1f}: {linha(cont[j] / n)}")
