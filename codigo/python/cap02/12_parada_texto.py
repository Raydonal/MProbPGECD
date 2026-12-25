"""Cap. 2: Quando um modelo de linguagem para de escrever."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

R, H = 2000, 200
t = np.arange(1, H + 1)
modelos = {
    "A: q_t = 0,1": np.full(H, 0.1),
    "B: q_t = 1/(t+1)": 1 / (t + 1),
    "C: q_t = 1/(t+1)^2": 1 / (t + 1) ** 2,
}
teoria = {
    "A: q_t = 0,1": lambda n: 0.9 ** n,
    "B: q_t = 1/(t+1)": lambda n: 1 / (n + 1),
    "C: q_t = 1/(t+1)^2": lambda n: (n + 2) / (2 * (n + 1)),
}
g = Gerador(2027)
u = g.unif(R * H).reshape(R, H)
print(f"{R} textos simulados, horizonte de {H} símbolos")
print("(os mesmos números uniformes para os três modelos)")
for nome, q in modelos.items():
    para = u < q
    T = np.where(para.any(axis=1), para.argmax(axis=1) + 1, H + 1)
    print(f"\nModelo {nome}")
    for n in [10, 50, 200]:
        print(f"  P(T > {n:3d}): simulado = {np.mean(T > n):.4f},"
              f" teoria = {teoria[nome](n):.4f}")
print("\nLimites de P(T > n): A -> 0, B -> 0, C -> 0,5")
print("Modelo B: P(T = n) = 1/(n(n+1)), média de T infinita")
print("Só os 3 mais prováveis em A (fim: 0,1 < 0,3): q_t = 0,")
print("  P(T = infinito) = 1")
