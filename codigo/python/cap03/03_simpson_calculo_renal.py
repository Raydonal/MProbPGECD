"""Cap. 3: Paradoxo de Simpson no tratamento de cálculo renal."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

# Charig et al. (1986): sucessos / pacientes
dados = {
    "A (cirurgia aberta)": {"pequeno": (81, 87),
                            "grande": (192, 263)},
    "B (percutânea)": {"pequeno": (234, 270), "grande": (55, 80)},
}
for trat, grupos in dados.items():
    print(trat)
    s_tot = n_tot = 0
    for tam, (s, n) in grupos.items():
        print(f"  cálculo {tam:8s}: {s:3d}/{n:3d} = {s / n:.3f}")
        s_tot += s
        n_tot += n
    print(f"  total           : {s_tot:3d}/{n_tot:3d} = "
          f"{s_tot / n_tot:.3f}")
    peq = grupos["pequeno"][1] / n_tot
    print(f"  fração de cálculos pequenos = {peq:.3f}")

# Padronização: pesos comuns (todos os 700 pacientes)
n_peq = 87 + 270
n_gde = 263 + 80
w = n_peq / (n_peq + n_gde)
print(f"\nPeso comum dos pequenos = {w:.3f}")
for trat, grupos in dados.items():
    tp = grupos["pequeno"][0] / grupos["pequeno"][1]
    tg = grupos["grande"][0] / grupos["grande"][1]
    print(f"{trat}: taxa padronizada = {w * tp + (1 - w) * tg:.3f}")
