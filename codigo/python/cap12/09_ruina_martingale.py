"""Cap. 12: Ruína do jogador e a estratégia de dobrar a aposta."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

p = 18 / 37  # roleta europeia, no vermelho
q = 1 - p


def sucesso(i, N, p):                        # P(atingir N antes de 0)
    r = (1 - p) / p
    return i / N if r == 1 else (r ** i - 1) / (r ** N - 1)


print("Probabilidade de dobrar o capital na roleta (p = 18/37)")
print("Apostas de 10% (10 -> 20 unidades) :",
      f"{sucesso(10, 20, p):.4f}")
print("Apostas de 1%  (100 -> 200)        :",
      f"{sucesso(100, 200, p):.4f}")
print(f"Tudo numa só aposta (jogo ousado)  : {p:.4f}")
# Jogo justo: simulação de 0 a +-10 (de 10 a 0 ou 20)
g = Gerador(2027)
J = 2000
ganhou, dur = np.zeros(J), np.zeros(J)
for j in range(J):
    s, n = 10, 0
    while 0 < s < 20:
        s += 1 if g.unif(1)[0] < 0.5 else -1
        n += 1
    ganhou[j], dur[j] = s == 20, n
print(f"\nJogo justo, de 10 a 0 ou 20 ({J} jogos)")
print(f"P(chegar a 20): simulada {ganhou.mean():.4f} ; "
      f"exata {0.5:.4f}")
print(f"Duração média : simulada {dur.mean():.2f} ; "
      "exata i(N-i) = 100")
# Estratégia "martingale": capital 1023 = 1 + 2 + ... + 512
s10 = 1 - q ** 10                            # P(ciclo termina em +1)
print("\nDobrar a aposta com 1023 fichas (até 10 derrotas seguidas)")
print(f"P(perder 10 seguidas)     = {q ** 10:.5f}")
e1 = s10 - 1023 * q ** 10
print(f"Ganho esperado por ciclo  = {e1:.4f} fichas")
k = np.arange(100)
Enoite = 100 * s10 ** 100 + np.sum(s10 ** k * (1 - s10) * (k - 1023))
print(f"P(noite com +100)         = {s10 ** 100:.4f}")
print(f"Ganho esperado na noite   = {Enoite:.2f} fichas")
noites = 1000
res = np.zeros(noites)
for m in range(noites):
    k = 0
    while True:
        perdas = 0
        while perdas < 10 and g.unif(1)[0] >= p:
            perdas += 1
        if perdas == 10:
            res[m] = k - 1023
            break
        k += 1
        if k == 100:
            res[m] = 100
            break
print(f"Simulação de {noites} noites: "
      f"P(+100) = {np.mean(res == 100):.4f}, "
      f"média = {res.mean():.2f}")
