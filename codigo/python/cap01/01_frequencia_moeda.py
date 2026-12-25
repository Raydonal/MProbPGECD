"""Cap. 1: Regularidade estatística: frequência relativa de caras."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
cara = g.unif(10000) < 0.5             # 1 = cara, 0 = coroa

print("    n  caras   r_n(cara)  |r_n - 1/2|")
for n in [10, 100, 1000, 10000]:
    k = int(cara[:n].sum())
    r = k / n
    print(f"{n:5d} {k:6d} {r:11.4f} {abs(r - 0.5):12.4f}")

# Registros históricos (lançamentos reais de moeda)
hist = [("Buffon", 4040, 2048), ("Pearson", 24000, 12012),
        ("Kerrich", 10000, 5067)]
print("\nRegistros históricos")
for nome, n, k in hist:
    print(f"{nome:8s} n = {n:5d}  caras = {k:5d}  r_n = {k / n:.4f}")
