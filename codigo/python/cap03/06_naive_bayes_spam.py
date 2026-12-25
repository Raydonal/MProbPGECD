"""Cap. 3: Um filtro de spam naive Bayes."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Treino: 400 spam e 600 legítimas; nº de mensagens com cada palavra
palavras = ["grátis", "promoção", "clique", "urgente",
            "reunião", "relatório"]
n_s, n_h = 400, 600
c_s = np.array([240, 160, 200, 120, 8, 4])
c_h = np.array([12, 30, 24, 60, 180, 150])
p_s = (c_s + 1) / (n_s + 2)          # suavização de Laplace
p_h = (c_h + 1) / (n_h + 2)
print("palavra     P(w|spam)  P(w|leg)  log RV(pres)  log RV(aus)")
for w, a, b in zip(palavras, p_s, p_h):
    print(f"{w:10s}  {a:9.3f}  {b:8.3f}  {np.log(a / b):12.2f}"
          f"  {np.log((1 - a) / (1 - b)):11.2f}")


def posterior(x):
    """x: vetor 0/1 de presença das palavras."""
    lo = np.log(n_s / n_h)
    contrib = np.where(x == 1, np.log(p_s / p_h),
                       np.log((1 - p_s) / (1 - p_h)))
    lo += contrib.sum()
    return 1 / (1 + np.exp(-lo)), lo


for nome, x in [("'clique grátis, urgente'", [1, 0, 1, 1, 0, 0]),
                ("'relatório da reunião, urgente'",
                 [0, 0, 0, 1, 1, 1]),
                ("'promoção: reunião grátis'", [1, 1, 0, 0, 1, 0])]:
    pr, lo = posterior(np.array(x))
    print(f"\n{nome}")
    print(f"  log-chance a posteriori = {lo:.2f}, P(spam) = {pr:.4f}")
