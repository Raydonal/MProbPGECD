"""Cap. 11: Normalidade assintótica do EMV da taxa exponencial."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
lam, R, z = 2.0, 4000, 1.959964
print(f"Exp(lambda = {lam:g}): EMV = 1/media, {R} replicas")
print("Informacao de Fisher I(lambda) = 1/lambda^2 = 0.25")
print("   n   media EMV  n*Var(EMV)  cob. Wald  cob. log")
for n in (10, 50, 400):
    x = -np.log(g.unif(R * n)).reshape(R, n) / lam
    est = 1 / x.mean(axis=1)
    wald = np.abs(est - lam) <= z * est / np.sqrt(n)
    lg = np.abs(np.log(est) - np.log(lam)) <= z / np.sqrt(n)
    print(f"{n:4d}   {est.mean():9.3f}  {n * est.var(ddof=1):10.3f}"
          f"  {wald.mean():9.3f}  {lg.mean():8.3f}")
print("Limite: n*Var -> lambda^2 = 4, cobertura -> 0.95")
