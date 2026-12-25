"""Cap. 3: O caso Sally Clark e a falácia do promotor."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

p1 = 1 / 8543
print("Argumento de Meadow (independência)")
print(f"P(duas SMSI) = (1/8543)^2 = 1/{1 / p1**2:,.0f}"
      .replace(",", "."))

# Dependência: P(2a SMSI | 1a) muito maior que p1
for p2 in (1 / 300, 1 / 100):
    p = p1 * p2
    print(f"P(2a|1a) = 1/{1 / p2:.0f}: P(duas SMSI) = 1/"
          f"{1 / p:,.0f}".replace(",", "."))

# Comparar hipóteses: razão de chances a posteriori (Hill, 2004)
print("\nChance (duas SMSI : dois homicídios) e P(inocente)")
for r in (4.5, 9.0):
    print(f"  {r}:1  ->  P(inocente | duas mortes) = "
          f"{r / (1 + r):.3f}")

# Falácia do promotor em DNA
pm, pop = 1e-6, 5e6
esperados = pm * (pop - 1)
print("\nDNA: P(coincidência ao acaso) = 1 em 1 milhão")
print("Inocentes compatíveis esperados em 5 milhões: "
      f"{esperados:.1f}")
print(f"P(culpado | compatível) = {1 / (1 + esperados):.3f}")
