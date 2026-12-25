"""Figuras do Cap. 13: Grafos aleatórios."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
import matplotlib.pyplot as plt  # noqa: E402
from matplotlib.ticker import FuncFormatter  # noqa: E402
from scipy import sparse  # noqa: E402
from scipy.sparse.csgraph import connected_components  # noqa: E402
from scipy.stats import binom, poisson  # noqa: E402
from comum.estilo_livro import (  # noqa: E402
    COR, CATEG, aplicar_estilo, salvar)

aplicar_estilo()
CAP = "cap13"
virg = FuncFormatter(lambda v, _: f"{v:g}".replace(".", ","))


def gnp(rng, n, p):
    """Arestas de G(n, p) (i < j) como arrays."""
    m = rng.binomial(n * (n - 1) // 2, p)
    idx = rng.choice(n * (n - 1) // 2, size=m, replace=False)
    i = np.floor((1 + np.sqrt(1 + 8 * idx)) / 2).astype(int)
    j = idx - i * (i - 1) // 2
    return i, j


def adj(n, i, j):
    a = sparse.coo_matrix((np.ones(len(i)), (i, j)), shape=(n, n))
    return (a + a.T).tocsr()


def tamanhos(n, i, j):
    _, rot = connected_components(adj(n, i, j), directed=False)
    return np.sort(np.bincount(rot))[::-1], rot


def rho(c):
    if c <= 1:
        return 0.0
    r = 1.0
    for _ in range(3000):
        r = 1 - np.exp(-c * r)
    return r


def layout(n, i, j, rng, it=300):
    """Fruchterman-Reingold simples."""
    x = rng.uniform(-1, 1, size=(n, 2))
    k = 1.6 / np.sqrt(n)
    t = 0.1
    for _ in range(it):
        d = x[:, None, :] - x[None, :, :]
        r = np.sqrt((d**2).sum(-1)) + 1e-9
        f = (k * k / r**2)[:, :, None] * d
        desl = f.sum(1)
        de = x[i] - x[j]
        re = np.sqrt((de**2).sum(-1))[:, None] + 1e-9
        fa = de * re / k
        np.add.at(desl, i, -fa)
        np.add.at(desl, j, fa)
        desl -= 0.15 * x * np.sqrt((x**2).sum(-1))[:, None]
        nd = np.sqrt((desl**2).sum(-1))[:, None] + 1e-9
        x += desl / nd * np.minimum(nd, t)
        t *= 0.985
    return x


def fig_grafos_exemplos():
    rng = np.random.default_rng(13)
    n = 150
    fig, axs = plt.subplots(1, 3, figsize=(6.2, 2.3))
    for ax, c in zip(axs, [0.5, 1.0, 2.0]):
        i, j = gnp(rng, n, c / n)
        tam, rot = tamanhos(n, i, j)
        maior = np.argmax(np.bincount(rot))
        x = layout(n, i, j, rng)
        for a, b in zip(i, j):
            ax.plot(*x[[a, b]].T, color=COR["cinza"], lw=0.5,
                    zorder=1)
        cor = np.where(rot == maior, CATEG[1], CATEG[0])
        ax.scatter(x[:, 0], x[:, 1], s=6, c=cor, zorder=2,
                   linewidths=0)
        ax.set_title(f"$c={c:g}$".replace(".", "{,}")
                     + f": maior componente {tam[0]}", fontsize=8)
        ax.set_xticks([])
        ax.set_yticks([])
        ax.grid(False)
        for s in ax.spines.values():
            s.set_visible(False)
    fig.tight_layout()
    salvar(fig, CAP, "grafos_exemplos")


def fig_graus():
    rng = np.random.default_rng(3)
    n, c = 2000, 3.0
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.5))
    i, j = gnp(rng, n, c / n)
    g = np.bincount(np.concatenate([i, j]), minlength=n)
    k = np.arange(0, 12)
    obs = np.bincount(g, minlength=12)[:12] / n
    a1.bar(k, obs, color=CATEG[0], width=0.7,
           label="frequência observada")
    a1.plot(k, poisson.pmf(k, c), "o", color=CATEG[1], ms=4,
            label=r"$\mathrm{Poi}(3)$")
    a1.set_xlabel("grau $k$")
    a1.set_ylabel("proporção de vértices")
    a1.yaxis.set_major_formatter(virg)
    a1.legend(fontsize=7)
    a1.set_title("$G(2000;\\,3/n)$", fontsize=8)
    ns = np.array([20, 50, 100, 200, 500, 1000, 2000, 5000])
    vt = []
    for m in ns:
        kk = np.arange(0, m)
        vt.append(0.5 * np.abs(binom.pmf(kk, m - 1, c / m)
                               - poisson.pmf(kk, c)).sum()
                  + 0.5 * poisson.sf(m - 1, c))
    a2.loglog(ns, vt, "o-", color=CATEG[0], ms=3,
              label=r"$d_{VT}(\mathrm{Bin},\mathrm{Poi})$")
    a2.loglog(ns, (ns - 1) * (c / ns)**2, "--", color=CATEG[1],
              label="cota de Le Cam $(n-1)p^2$")
    a2.set_xlabel("$n$")
    a2.legend(fontsize=7)
    a2.set_title("lei do grau de um vértice", fontsize=8)
    fig.tight_layout()
    salvar(fig, CAP, "graus")


def tem_triangulo(n, i, j):
    a = adj(n, i, j)
    return (a @ a).multiply(a).sum() > 0


def fig_limiares():
    rng = np.random.default_rng(7)
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.6))
    cs = np.linspace(0.2, 4, 12)
    for cor, n in zip(CATEG, [50, 200, 2000]):
        f = [np.mean([tem_triangulo(n, *gnp(rng, n, c / n))
                      for _ in range(150)]) for c in cs]
        a1.plot(cs, f, "o-", ms=2.5, color=cor, label=f"$n={n}$")
    cc = np.linspace(0, 4, 100)
    a1.plot(cc, 1 - np.exp(-cc**3 / 6), "k--", lw=1,
            label=r"$1-e^{-c^3/6}$")
    a1.set_xlabel("$c$, com $p=c/n$")
    a1.set_ylabel("P(há triângulo)")
    a1.legend(fontsize=7)
    a1.yaxis.set_major_formatter(virg)
    a1.xaxis.set_major_formatter(virg)
    cs = np.linspace(-2, 4, 13)
    for cor, n in zip(CATEG, [50, 200, 2000]):
        f = []
        for c in cs:
            p = (np.log(n) + c) / n
            f.append(np.mean([tamanhos(n, *gnp(rng, n, p))[0][0] == n
                              for _ in range(150)]))
        a2.plot(cs, f, "o-", ms=2.5, color=cor, label=f"$n={n}$")
    cc = np.linspace(-2, 4, 100)
    a2.plot(cc, np.exp(-np.exp(-cc)), "k--", lw=1,
            label=r"$e^{-e^{-c}}$")
    a2.set_xlabel(r"$c$, com $p=(\log n+c)/n$")
    a2.set_ylabel("P(conexo)")
    a2.legend(fontsize=7)
    a2.yaxis.set_major_formatter(virg)
    fig.tight_layout()
    salvar(fig, CAP, "limiares")


def fig_gigante():
    rng = np.random.default_rng(11)
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.6))
    cs = np.linspace(0.2, 3, 29)
    for cor, n in zip(CATEG, [200, 2000, 20000]):
        L1, L2 = [], []
        for c in cs:
            t = [tamanhos(n, *gnp(rng, n, c / n))[0]
                 for _ in range(8)]
            L1.append(np.mean([x[0] for x in t]) / n)
            L2.append(np.mean([x[1] for x in t]))
        a1.plot(cs, L1, "o", ms=2.5, color=cor, label=f"$n={n}$")
        a2.plot(cs, L2, "o-", ms=2.5, color=cor, label=f"$n={n}$")
    cc = np.linspace(0.2, 3, 200)
    a1.plot(cc, [rho(c) for c in cc], "k-", lw=1,
            label=r"$\rho(c)$")
    a1.set_xlabel("$c=np$")
    a1.set_ylabel("$L_1/n$")
    a1.legend(fontsize=7)
    a1.xaxis.set_major_formatter(virg)
    a1.yaxis.set_major_formatter(virg)
    a2.set_xlabel("$c=np$")
    a2.set_ylabel("$L_2$ (segunda maior)")
    a2.set_yscale("log")
    a2.legend(fontsize=7)
    a2.xaxis.set_major_formatter(virg)
    fig.tight_layout()
    salvar(fig, CAP, "gigante")


def exploracao(rng, n, c):
    """Passeio da exploração: A_t = A_{t-1} - 1 + Bin(U, c/n)."""
    p = c / n
    a, u = 1, n - 1
    caminho = [1]
    for _ in range(n - 1):
        if a == 0:
            a, u = 1, u - 1
        eta = rng.binomial(u, p)
        a, u = a - 1 + eta, u - eta
        caminho.append(a)
        if u == 0 and a == 0:
            break
    return np.array(caminho)


def fig_exploracao():
    rng = np.random.default_rng(5)
    n = 2000
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.5))
    for ax, c, cor in zip(axs, [0.8, 1.6], CATEG):
        y = exploracao(rng, n, c)
        ax.plot(np.arange(len(y)), y, color=cor, lw=0.8)
        ax.set_xlabel("passo $t$ da exploração")
        ax.set_title(f"$c={c:g}$".replace(".", "{,}"), fontsize=8)
    axs[0].set_ylabel("ativos $A_t$")
    t = np.arange(n)
    axs[1].plot(t, n * (1 - t / n - np.exp(-1.6 * t / n)), "--",
                color=COR["cinza"], lw=0.9)
    axs[1].set_ylim(bottom=0)
    fig.tight_layout()
    salvar(fig, CAP, "exploracao")


def ccdf(ax, g, cor, rot):
    k = np.sort(g[g > 0])
    s = 1 - np.arange(len(k)) / len(k)
    ax.loglog(k, s, ".", ms=2, color=cor, label=rot)


def ba(rng, n, m):
    """Ligação preferencial: cada novo vértice liga-se a m antigos."""
    alvos = []
    for v in range(m):
        alvos += [v] * m
    for v in range(m, n):
        esc = set()
        while len(esc) < m:
            esc.add(alvos[rng.integers(len(alvos))])
        for w in esc:
            alvos += [v, w]
    return np.bincount(np.array(alvos), minlength=n)


def fig_redes_graus():
    rng = np.random.default_rng(17)
    n = 20000
    fig, ax = plt.subplots(figsize=(4.4, 2.8))
    i, j = gnp(rng, n, 4 / n)
    ccdf(ax, np.bincount(np.concatenate([i, j]), minlength=n),
         CATEG[0], "Erdős–Rényi, $c=4$")
    d = np.floor(1.5 * rng.uniform(size=n)**(-2 / 3)).astype(int)
    ccdf(ax, d, CATEG[1], "Pareto, $P(D\\geq k)\\approx k^{-1{,}5}$")
    ccdf(ax, ba(rng, n, 2), CATEG[2],
         "ligação preferencial, $m=2$")
    k = np.logspace(0.6, 3, 20)
    ax.loglog(k, 2.5 * k**-2.0, "k--", lw=0.8)
    ax.text(150, 2.5 * 150**-2.0 * 2, "$k^{-2}$", fontsize=8)
    ax.set_xlabel("grau $k$")
    ax.set_ylabel(r"$P(D\geq k)$")
    ax.set_ylim(1 / n / 2, 1.5)
    ax.legend(fontsize=7, loc="lower left")
    fig.tight_layout()
    salvar(fig, CAP, "redes_graus")


def fig_epidemia():
    rng = np.random.default_rng(23)
    n = 20000
    Ts = np.linspace(0.02, 0.6, 30)
    fig, ax = plt.subplots(figsize=(4.6, 2.7))
    i, j = gnp(rng, n, 4 / n)
    d = np.minimum(np.floor(1.5 * rng.uniform(size=n)**(-2 / 3)),
                   100).astype(int)
    if d.sum() % 2:
        d[0] += 1
    s = rng.permutation(np.repeat(np.arange(n), d))
    ci, cj = s[0::2], s[1::2]
    ok = ci != cj
    ci, cj = ci[ok], cj[ok]
    nu = (d * (d - 1)).sum() / d.sum()
    for cor, (a, b), rot in [(CATEG[0], (i, j), "Erdős–Rényi, $c=4$"),
                             (CATEG[1], (ci, cj),
                              "configuração (Pareto)")]:
        f = []
        for T in Ts:
            m = rng.uniform(size=len(a)) < T
            f.append(tamanhos(n, a[m], b[m])[0][0] / n)
        ax.plot(Ts, f, "o", ms=2.5, color=cor, label=rot)
    ax.plot(Ts, [rho(4 * T) for T in Ts], "k-", lw=0.9,
            label=r"$\rho(cT)$")
    ax.axvline(0.25, color=CATEG[0], ls=":", lw=0.9)
    ax.axvline(1 / nu, color=CATEG[1], ls=":", lw=0.9)
    ax.set_xlabel("probabilidade de transmissão $T$")
    ax.set_ylabel("fração atingida")
    ax.xaxis.set_major_formatter(virg)
    ax.yaxis.set_major_formatter(virg)
    ax.legend(fontsize=7)
    fig.tight_layout()
    salvar(fig, CAP, "epidemia")


def fig_sbm():
    from scipy.stats import norm
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.6))
    ks = np.arange(0, 13)
    for cor, (a, b) in zip(CATEG, [(5.5, .5), (5, 1), (4.5, 1.5),
                                    (4, 2)]):
        r = (a - b) ** 2 / (2 * (a + b))
        u = r ** ks + (1 - r ** ks) / (1 - r)
        rot = (f"$a={a:g}$, $b={b:g}$ ($\\kappa={r:.2f}$)"
               .replace(".", ","))
        a1.plot(ks, r ** ks / u, "o-", ms=2.5, color=cor, label=rot)
        if r > 1:
            a1.axhline(1 - 1 / r, color=cor, lw=0.8, ls=":")
    a1.set_xticks(range(0, 13, 2))
    a1.set_xlabel("profundidade $k$")
    a1.set_ylabel(r"$\rho_k^2$")
    a1.legend(fontsize=6)
    a1.yaxis.set_major_formatter(virg)
    k = np.arange(80)
    S, O = np.meshgrid(k, k, indexing="ij")
    lams = np.linspace(-1, 1, 81)
    for cor, c in zip(CATEG, [1.5, 3, 6]):
        err = []
        for lam in lams:
            a, b = c * (1 + lam), c * (1 - lam)
            ps, po = poisson.pmf(k, a / 2), poisson.pmf(k, b / 2)
            z = (1 + S - O) / np.sqrt(1 + S + O)
            pp = ps[:, None] * po[None, :]
            err.append(np.sum(pp * norm.cdf(-z)))
        a2.plot(lams, err, "-", color=cor, label=f"$c={c:g}$"
                .replace(".", ","))
    a2.axhline(norm.cdf(-1), color="k", lw=0.8, ls="--",
               label="sem o grafo")
    a2.set_xlabel(r"$\lambda=(a-b)/(a+b)$")
    a2.set_ylabel("erro de classificação")
    a2.legend(fontsize=6)
    a2.xaxis.set_major_formatter(virg)
    a2.yaxis.set_major_formatter(virg)
    fig.tight_layout()
    salvar(fig, CAP, "sbm")


if __name__ == "__main__":
    fig_grafos_exemplos()
    fig_graus()
    fig_limiares()
    fig_gigante()
    fig_exploracao()
    fig_redes_graus()
    fig_epidemia()
    fig_sbm()
