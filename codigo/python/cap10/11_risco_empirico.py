"""Cap. 10: Minimização do risco empírico com limiares."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from comum.gerador import Gerador  # noqa: E402

g = Gerador(2027)
N = 5000
x = g.unif(N)
ruido = g.unif(N) < 0.2
y = (x > 0.3) != ruido          # rótulo com 20% de troca
th = np.arange(1001) / 1000
R = 0.2 + 0.6 * np.abs(th - 0.3)   # risco verdadeiro
print("Risco verdadeiro: R(theta) = 0,2 + 0,6 |theta - 0,3|")
print("     n  theta_hat  R(theta_hat)  sup|R_n - R|")
for n in [50, 500, 5000]:
    xn, yn = x[:n], y[:n]
    Rn = np.array([np.mean((xn > t) != yn) for t in th])
    j = int(np.argmin(Rn))
    print(f"{n:6d} {th[j]:10.3f} {R[j]:13.4f} "
          f"{np.max(np.abs(Rn - R)):13.4f}")
