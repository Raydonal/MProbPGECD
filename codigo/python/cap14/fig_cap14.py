"""Figuras do Cap. 14: Grafos causais e inferência causal."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
import matplotlib.pyplot as plt  # noqa: E402
from matplotlib.ticker import FuncFormatter  # noqa: E402
from comum.estilo_livro import (  # noqa: E402
    COR, CATEG, aplicar_estilo, salvar)

aplicar_estilo()
CAP = "cap14"
DO = "$\\mathbb{P}(Y=1\\mid \\mathrm{do}(t))$"
virg = FuncFormatter(lambda v, _: f"{v:g}".replace(".", ","))


def fig_simpson():
    nA = np.array([87, 263]); sA = np.array([81, 192])
    nB = np.array([270, 80]); sB = np.array([234, 55])
    pz = 357 / 700
    w = np.array([pz, 1 - pz])
    obs = [sA.sum() / 350, sB.sum() / 350]
    aj = [np.sum(sA / nA * w), np.sum(sB / nB * w)]
    fig, ax = plt.subplots(figsize=(6.2, 2.4))
    grupos = ["$\\mathbb{P}(Y=1\\mid T=t)$\n(dados agregados)",
              DO + "\nse $Z$ é causa comum",
              DO + "\nse $Z$ é mediador"]
    vals = [obs, aj, obs]
    xs = np.arange(3)
    for j, (rot, c) in enumerate([("A", CATEG[0]), ("B", CATEG[1])]):
        v = [vv[j] for vv in vals]
        ax.bar(xs + (j - 0.5) * 0.34, v, 0.32, color=c, label=rot)
        for xx, vv in zip(xs, v):
            ax.text(xx + (j - 0.5) * 0.34, vv + 0.004,
                    f"{vv:.3f}".replace(".", ","), ha="center",
                    fontsize=7)
    ax.set_xticks(xs)
    ax.set_xticklabels(grupos, fontsize=7.5)
    ax.set_ylim(0.70, 0.89)
    ax.yaxis.set_major_formatter(virg)
    ax.set_ylabel("taxa de sucesso")
    ax.legend(title="tratamento", fontsize=7, title_fontsize=7,
              loc="upper center", ncol=2)
    salvar(fig, CAP, "simpson_causal")


def fig_berkson():
    rng = np.random.default_rng(14)
    n = 1500
    x = rng.normal(size=n); z = rng.normal(size=n)
    s = x + z + rng.normal(size=n)
    sel = s > np.quantile(s, 0.9)
    fig, ax = plt.subplots(1, 2, figsize=(6.2, 2.6), sharey=True)
    for k, (titulo, m) in enumerate([("toda a população", None),
                                     ("só os contratados", sel)]):
        a = ax[k]
        a.scatter(x, z, s=4, color=COR["cinza"], alpha=0.25, lw=0)
        xx = x if m is None else x[m]
        zz = z if m is None else z[m]
        if m is not None:
            a.scatter(xx, zz, s=6, color=CATEG[1], lw=0)
        b = np.polyfit(xx, zz, 1)
        t = np.linspace(xx.min(), xx.max(), 2)
        a.plot(t, np.polyval(b, t), color=COR["primaria"], lw=1.4)
        r = np.corrcoef(xx, zz)[0, 1]
        a.set_title(f"{titulo}: correlação "
                    f"{r:.2f}".replace(".", ","), fontsize=8)
        a.set_xlabel("talento $X$")
        a.xaxis.set_major_formatter(virg)
    ax[0].set_ylabel("contatos $Z$")
    ax[0].yaxis.set_major_formatter(virg)
    salvar(fig, CAP, "berkson")


def fig_ipw():
    rng = np.random.default_rng(2027)
    px = np.array([0.5, 0.3, 0.2])
    p0 = np.array([0.05, 0.15, 0.30])
    p1 = np.array([0.10, 0.20, 0.40])
    ate = np.sum(px * (p1 - p0))

    def rep(e, n):
        x = rng.choice(3, size=n, p=px)
        t = rng.random(n) < e[x]
        y = np.where(t, rng.random(n) < p1[x], rng.random(n) < p0[x])
        ing = y[t].mean() - y[~t].mean()
        ht = np.mean(t * y / e[x] - (1 - t) * y / (1 - e[x]))
        return ing, ht

    e = np.array([0.2, 0.5, 0.8])
    R = np.array([rep(e, 2000) for _ in range(2000)])
    fig, ax = plt.subplots(1, 2, figsize=(6.2, 2.6))
    bins = np.linspace(-0.02, 0.24, 60)
    ax[0].hist(R[:, 0], bins=bins, color=CATEG[1], alpha=0.8,
               label="diferença ingênua")
    ax[0].hist(R[:, 1], bins=bins, color=CATEG[0], alpha=0.8,
               label="IPW")
    ax[0].axvline(ate, color=COR["primaria"], lw=1.2, ls="--")
    ax[0].text(ate, ax[0].get_ylim()[1] * 0.80, " ATE",
               fontsize=7, color=COR["primaria"])
    ax[0].set_xlabel("estimativa ($n=2\\,000$)")
    ax[0].xaxis.set_major_formatter(virg)
    ax[0].set_ylim(0, ax[0].get_ylim()[1] * 1.35)
    ax[0].legend(fontsize=7, loc="upper left", ncol=2)
    eps = np.linspace(0.01, 0.3, 60)
    dp = []
    for ep in eps:
        ee = np.array([ep, 0.5, 1 - ep])
        v = np.sum(px * (p1 / ee + p0 / (1 - ee))) - ate ** 2
        dp.append(np.sqrt(v / 2000))
    ax[1].plot(eps, dp, color=CATEG[0])
    ax[1].set_xlabel("$\\varepsilon$: propensões $(\\varepsilon;"
                     "\\ 0{,}5;\\ 1-\\varepsilon)$")
    ax[1].set_ylabel("desvio-padrão do IPW")
    ax[1].xaxis.set_major_formatter(virg)
    ax[1].yaxis.set_major_formatter(virg)
    salvar(fig, CAP, "ipw")


if __name__ == "__main__":
    fig_simpson()
    fig_berkson()
    fig_ipw()
