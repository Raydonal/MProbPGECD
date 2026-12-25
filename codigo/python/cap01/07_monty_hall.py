"""Cap. 1: O problema de Monty Hall por simulação."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
R = 10000
u = g.unif(3 * R).reshape(R, 3)
carro = np.floor(3 * u[:, 0])
escolha = np.floor(3 * u[:, 1])
# u[:, 2] decide qual porta o apresentador abre quando há duas
# opções; não altera o resultado das estratégias, mas fica no
# código para o experimento ser fiel ao jogo.
fica = np.mean(escolha == carro)
troca = np.mean(escolha != carro)
print(f"{R} jogos")
print(f"Vitórias ficando:  {fica:.4f}  (teoria 1/3)")
print(f"Vitórias trocando: {troca:.4f}  (teoria 2/3)")
for n in [10, 100, 1000]:
    print(f"após {n:4d} jogos, troca vence em "
          f"{np.mean(escolha[:n] != carro[:n]):.3f}")
