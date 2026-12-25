"""Cap. 12: Uma cadeia de Markov para o tempo em Salvador."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
import pandas as pd  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

est = ["sol", "nublado", "chuva"]
P = np.array([[0.7, 0.2, 0.1],
              [0.3, 0.4, 0.3],
              [0.2, 0.3, 0.5]])


def mostra(M):
    print(pd.DataFrame(np.round(M, 4), index=est, columns=est))


print("P^2 (previsão para depois de amanhã):")
mostra(np.linalg.matrix_power(P, 2))
print("\nP^10 (as linhas quase iguais):")
mostra(np.linalg.matrix_power(P, 10))
# distribuição estacionária: pi (P - I) = 0 e soma(pi) = 1
A = np.vstack([(P - np.eye(3)).T, np.ones(3)])
pi_ = np.linalg.lstsq(A, np.array([0, 0, 0, 1.0]), rcond=None)[0]
print("\nDistribuição estacionária pi:")
print(pd.Series(np.round(pi_, 4), index=est).to_string())
print("Tempos médios de retorno 1/pi (dias):")
print(pd.Series(np.round(1 / pi_, 3), index=est).to_string())
# simulação de 20000 dias a partir do sol
g = Gerador(2027)
n = 20000
u = g.unif(n)
x = np.zeros(n + 1, dtype=int)
acum = np.cumsum(P, axis=1)
for t in range(n):
    x[t + 1] = np.argmax(u[t] < acum[x[t]])
freq = np.bincount(x[1:], minlength=3) / n
print(f"\nFrequências em {n} dias simulados:")
print(pd.Series(np.round(freq, 4), index=est).to_string())
dias = np.flatnonzero(x == 2)
print(f"Intervalo médio entre dias de chuva: "
      f"{np.diff(dias).mean():.3f} dias")
