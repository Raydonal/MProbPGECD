"""Cap. 1: Mega-Sena: prêmios, apostas múltiplas e vizinhos."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from math import comb

T = comb(60, 6)
print(f"Resultados possíveis: C(60,6) = {T}")
print(" k  apostas  sena (1 em)  quina (1 em)  quadra (1 em)")
for k in [6, 7, 8, 10, 12, 15]:
    s = comb(k, 6) / T
    q5 = comb(k, 5) * comb(60 - k, 1) / T
    q4 = comb(k, 4) * comb(60 - k, 2) / T
    print(f"{k:2d} {comb(k, 6):8d} {1 / s:12.0f} {1 / q5:13.1f}"
          f" {1 / q4:13.1f}")

print("\nAcertos de uma aposta simples (hipergeométrica)")
for j in range(7):
    pj = comb(6, j) * comb(54, 6 - j) / T
    print(f"j = {j}: {pj:.3e}")

sorteios = 2 * 52 * 50        # 2 por semana durante 50 anos
p = 1 / T
print(f"\nP(ganhar ao menos uma vez em {sorteios} sorteios)"
      f" = {1 - (1 - p) ** sorteios:.2e}")
sem = comb(55, 6) / T
print(f"P(resultado sem dois números consecutivos) = {sem:.4f}")
print(f"P(ao menos um par de consecutivos)         = {1 - sem:.4f}")
