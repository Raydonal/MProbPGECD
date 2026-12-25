"""Cap. 8: Quantis de perdas: Edgeworth e ponto de sela."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
from scipy.special import gammainc, gammaln  # noqa: E402
from scipy.stats import norm  # noqa: E402

lam, a, th = 10.0, 0.5, 2.0  # N ~ Poi(10), Y ~ Gama(0,5; escala 2)
mY = [th ** r * np.exp(gammaln(a + r) - gammaln(a)) for r in range(5)]
k1, k2, k3, k4 = (lam * mY[r] for r in range(1, 5))
g1, g2 = k3 / k2 ** 1.5, k4 / k2 ** 2
print(f"Cumulantes: k1 = {k1:.1f}, k2 = {k2:.1f}, k3 = {k3:.1f},"
      f" k4 = {k4:.1f}")
print(f"Assimetria = {g1:.4f}, excesso de curtose = {g2:.4f}")

npois = np.arange(1, 121)
wpois = np.exp(-lam + npois * np.log(lam) - gammaln(npois + 1))


def F_exata(x):
    return np.exp(-lam) + np.sum(wpois * gammainc(npois * a, x / th))


def F_edgeworth(x):
    z = (x - k1) / np.sqrt(k2)
    corr = (g1 / 6 * (z ** 2 - 1) + g2 / 24 * (z ** 3 - 3 * z)
            + g1 ** 2 / 72 * (z ** 5 - 10 * z ** 3 + 15 * z))
    return norm.cdf(z) - norm.pdf(z) * corr


def F_sela(x):                   # Lugannani-Rice, x > E(S)
    u = (1 - (lam * a * th / x) ** (1 / (a + 1))) / th
    K = lam * ((1 - th * u) ** (-a) - 1)
    K2 = lam * a * (a + 1) * th ** 2 * (1 - th * u) ** (-a - 2)
    w = np.sign(u) * np.sqrt(2 * (u * x - K))
    v = u * np.sqrt(K2)
    return norm.cdf(w) - norm.pdf(w) * (1 / v - 1 / w)


def quantil(F, al, lo=k1 + 1e-6, hi=200.0):
    for _ in range(80):
        mid = (lo + hi) / 2
        lo, hi = (mid, hi) if F(mid) < al else (lo, mid)
    return (lo + hi) / 2


print("\nP(S > x)")
print("   x    exata    normal  Edgeworth  ponto de sela")
for x in [20, 25, 30, 35]:
    zn = 1 - norm.cdf((x - k1) / np.sqrt(k2))
    print(f"{x:4d} {1 - F_exata(x):8.5f} {zn:9.5f}"
          f" {1 - F_edgeworth(x):10.5f} {1 - F_sela(x):14.5f}")
print("\nQuantis (VaR) da perda anual S")
print("  nível   exato  normal  Cornish-Fisher  ponto de sela")
for al in [0.95, 0.99, 0.995, 0.999]:
    z = norm.ppf(al)
    cf = (z + g1 / 6 * (z ** 2 - 1) + g2 / 24 * (z ** 3 - 3 * z)
          - g1 ** 2 / 36 * (2 * z ** 3 - 5 * z))
    print(f"{al:7.3f} {quantil(F_exata, al):7.2f}"
          f" {k1 + z * np.sqrt(k2):7.2f}"
          f" {k1 + cf * np.sqrt(k2):15.2f}"
          f" {quantil(F_sela, al):14.2f}")
