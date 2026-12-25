"""Cap. 1: Contagem em ciência de dados (reamostragem, validação)."""
import sys
from math import ceil, comb, exp, factorial, lgamma, log, sqrt
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402


def lchoose(n, k):
    return lgamma(n + 1) - lgamma(k + 1) - lgamma(n - k + 1)


print("1. Reamostragem: fração esperada de observações distintas")
print("     n   P(fora da amostra)   fração distinta")
for n in [10, 100, 1000, 10000]:
    q = (1 - 1 / n) ** n
    print(f"{n:6d} {q:14.4f} {1 - q:17.4f}")
print(f"limite 1 - 1/e = {1 - exp(-1):.4f}")
g = Gerador(2027)
n, R = 100, 2000
idx = np.floor(n * g.unif(R * n)).reshape(R, n)
frac = np.mean([len(set(linha)) / n for linha in idx])
print(f"Simulação ({R} reamostras, n = {n}): {frac:.4f}")

print("\n2. Validação cruzada: N = 1000, 20 positivos, 10 lotes")
N, Rp, K, m = 1000, 20, 10, 100
S = []
for j in range(1, K + 1):
    if m * j > N - Rp:
        S.append(0.0)
    else:
        lp = lchoose(N - Rp, m * j) - lchoose(N, m * j)
        S.append(comb(K, j) * exp(lp))
print(f"P(um lote fixo sem positivos) = {S[0] / K:.4f}")
print(f"S1 = {S[0]:.4f}  S2 = {S[1]:.4f}  S3 = {S[2]:.4f}")
uniao = sum((-1) ** j * S[j] for j in range(K))
print(f"Bonferroni: S1-S2 = {S[0] - S[1]:.4f},"
      f" S1-S2+S3 = {S[0] - S[1] + S[2]:.4f}")
print(f"Exata: P(algum lote sem positivos) = {uniao:.4f}")

print("\n3. Deduplicação por resumos de b bits")
for Nd in [10 ** 6, 10 ** 7]:
    for b in [32, 64]:
        pares = comb(Nd, 2) / 2.0 ** b
        print(f"N = {Nd:.0e}, b = {b}: pares colididos"
              f" em média = {pares:.4g}")

print("\n4. Vazamento: 10 pares duplicados, N = 1000, teste 200")
Nt, nte, D = 1000, 200, 10
pp = 2 * (Nt - nte) * nte / (Nt * (Nt - 1))
print(f"P(um par fixo separado) = {pp:.4f}")
tot = sum(comb(D, j) * comb(Nt - 2 * D, nte - 2 * j)
          for j in range(D + 1))
pnv = tot / comb(Nt, nte)
print(f"P(nenhum par separado) = {pnv:.4f}")
print(f"Média de pares separados = {D * pp:.4f}")

print("\n5. Teste de permutação: n = 8 pares, acertos ao acaso")


def desarranjos(k):
    return round(factorial(k) * sum((-1) ** j / factorial(j)
                                    for j in range(k + 1)))


n = 8
q = [comb(n, k) * desarranjos(n - k) / factorial(n)
     for k in range(n + 1)]
for k in [2, 3, 4, 5]:
    print(f"P(acertos >= {k}) = {sum(q[k:]):.4f}")

print("\n6. Tamanho de amostra para |p_n - p| < eps com prob. 1-d")
eps, d = 0.01, 0.05
print(f"Bernoulli (Tchebychev): n >= {ceil(1 / (4 * eps ** 2 * d))}")
print(f"Hoeffding:              n >= "
      f"{ceil(log(2 / d) / (2 * eps ** 2))}")

print("\n7. Stirling: n! / [sqrt(2 pi n)(n/e)^n]")
for n in [1, 5, 10, 20]:
    s = sqrt(2 * np.pi * n) * (n / np.e) ** n
    print(f"n = {n:2d}: razão = {factorial(n) / s:.5f},"
          f" exp(1/(12n)) = {exp(1 / (12 * n)):.5f}")
