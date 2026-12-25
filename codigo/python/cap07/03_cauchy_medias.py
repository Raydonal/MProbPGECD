"""Cap. 7: Médias que não se estabilizam: Cauchy x normal."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
n = 100000
cauchy = np.tan(np.pi * (g.unif(n) - 0.5))
normal = g.normal(n)
mc = np.cumsum(cauchy) / np.arange(1, n + 1)
mn = np.cumsum(normal) / np.arange(1, n + 1)
print("      n   média Cauchy   média normal")
for k in [10, 100, 1000, 10000, 100000]:
    print(f"{k:7d} {mc[k - 1]:14.4f} {mn[k - 1]:14.4f}")
i = np.argmax(np.abs(cauchy))
print(f"Maior |valor| Cauchy: {cauchy[i]:.1f} (posição {i + 1})")
print(f"Maior |valor| normal: {np.max(np.abs(normal)):.2f}")
