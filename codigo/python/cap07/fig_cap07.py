"""Cap. 7: Figuras do capítulo (esperança como integral)."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import matplotlib.pyplot as plt  # noqa: E402
import numpy as np  # noqa: E402
from matplotlib.ticker import FuncFormatter  # noqa: E402
from scipy.stats import binom, norm  # noqa: E402
from comum.estilo_livro import (  # noqa: E402
    COR, CATEG, aplicar_estilo, salvar)

aplicar_estilo()
CAP = "cap07"
VIRG = FuncFormatter(lambda v, p: f"{v:g}".replace(".", ","))


def virgula(ax, eixos="xy"):
    if "x" in eixos:
        ax.xaxis.set_major_formatter(VIRG)
    if "y" in eixos:
        ax.yaxis.set_major_formatter(VIRG)


def f_exemplo(x):
    return 0.55 + 0.35 * np.sin(2.2 * x) + 0.25 * np.cos(5.1 * x)


def riemann_lebesgue():
    x = np.linspace(0, 3, 1200)
    y = f_exemplo(x)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.7), sharey=True)
    ax = axs[0]
    bordas = np.linspace(0, 3, 13)
    for a, b in zip(bordas[:-1], bordas[1:]):
        h = f_exemplo((a + b) / 2)
        ax.add_patch(plt.Rectangle((a, 0), b - a, h, fc=CATEG[0],
                                   alpha=0.25, ec="white", lw=0.8))
    ax.plot(x, y, color=COR["primaria"])
    ax.set_title("Riemann: fatia o domínio", fontsize=9)
    ax.set_xlabel(r"$\omega$")
    ax.set_ylabel(r"$f(\omega)$")
    ax = axs[1]
    niveis = np.arange(0, 1.3, 0.15)
    for k, (a, b) in enumerate(zip(niveis[:-1], niveis[1:])):
        ax.fill_between(x, a, np.clip(y, a, b), where=y > a,
                        color=CATEG[2], alpha=0.15 + 0.07 * k, lw=0)
    ax.plot(x, y, color=COR["primaria"])
    j = 4
    a, b = niveis[j], niveis[j + 1]
    ax.axhline(a, color=COR["destaque"], lw=0.8, ls="--")
    ax.axhline(b, color=COR["destaque"], lw=0.8, ls="--")
    acima = (y >= a).astype(int)
    d = np.diff(np.r_[0, acima, 0])
    ini, fim = np.where(d == 1)[0], np.where(d == -1)[0] - 1
    for i0, i1 in zip(ini, fim):
        ax.plot([x[i0], x[i1]], [-0.04, -0.04], color=COR["destaque"],
                lw=3, solid_capstyle="butt", clip_on=False)
    ax.text(3.0, (a + b) / 2, r"$\Delta y$", color=COR["destaque"],
            ha="right", va="center", fontsize=8)
    ax.text(1.5, 1.12,
            r"em vermelho: $\{f \geq y\}$, o que a medida pesa",
            color=COR["destaque"], ha="center", fontsize=7)
    ax.set_title("Lebesgue: fatia a imagem", fontsize=9)
    ax.set_xlabel(r"$\omega$")
    for ax in axs:
        ax.set_ylim(-0.05, 1.25)
        ax.set_xlim(0, 3)
        virgula(ax)
    salvar(fig, CAP, "riemann_lebesgue")


def funcoes_simples():
    x = np.linspace(0, 3, 3000)
    y = 1.6 * f_exemplo(x)
    fig, axs = plt.subplots(1, 3, figsize=(6.2, 2.3), sharey=True)
    for ax, n in zip(axs, [1, 2, 3]):
        phi = np.minimum(np.floor(2 ** n * y) / 2 ** n, n)
        ax.plot(x, y, color=COR["primaria"], lw=1.2)
        ax.fill_between(x, 0, phi, step=None, color=CATEG[1],
                        alpha=0.3, lw=0)
        ax.plot(x, phi, color=CATEG[1], lw=1.2)
        for k in range(1, int(2 ** n * 2.2)):
            ax.axhline(k / 2 ** n, color="#DDE3EA", lw=0.5, zorder=0)
        ax.set_title(rf"$n={n}$: grade de passo $2^{{-{n}}}$",
                     fontsize=8.5)
        ax.set_xlabel(r"$\omega$")
        ax.grid(False)
        virgula(ax)
    axs[0].set_ylabel(r"$f$ e $\varphi_n$")
    salvar(fig, CAP, "funcoes_simples")


def media_area_fda():
    x = np.linspace(-3, 5, 800)
    F = norm.cdf(x, 1, 1.2)
    fig, ax = plt.subplots(figsize=(6.2, 2.6))
    ax.plot(x, F, color=COR["primaria"], lw=1.8)
    pos, neg = x >= 0, x <= 0
    ax.fill_between(x[pos], F[pos], 1, color=CATEG[0], alpha=0.3,
                    lw=0)
    ax.fill_between(x[neg], 0, F[neg], color=CATEG[1], alpha=0.45,
                    lw=0)
    ax.axhline(1, color=COR["cinza"], lw=0.6, ls="--")
    ax.axvline(0, color=COR["cinza"], lw=0.6)
    ax.axvline(1, color=COR["destaque"], lw=1, ls=":")
    ax.text(1.05, 0.08, r"$\mathrm{E}X$", color=COR["destaque"])
    ax.annotate(r"$A_+=\int_0^\infty \mathrm{P}(X>t)\,dt$",
                xy=(0.6, 0.85), xytext=(2.3, 0.5), fontsize=8.5,
                color=CATEG[0],
                arrowprops=dict(arrowstyle="->", color=CATEG[0],
                                lw=0.8))
    ax.annotate(r"$A_-=\int_{-\infty}^0 \mathrm{P}(X\leq t)\,dt$",
                xy=(-0.4, 0.06), xytext=(-2.9, 0.45), fontsize=8.5,
                color=CATEG[1],
                arrowprops=dict(arrowstyle="->", color=CATEG[1],
                                lw=0.8))
    ax.text(-2.0, 0.12, r"$F(t)$", color=COR["primaria"])
    ax.text(-2.9, 0.88, r"$\mathrm{E}X = A_+ - A_-$", fontsize=9.5)
    ax.set_xlabel("$t$")
    ax.set_ylim(0, 1.08)
    virgula(ax)
    salvar(fig, CAP, "media_area_fda")


def massa_escapa():
    fig, axs = plt.subplots(1, 3, figsize=(6.2, 2.4))
    ax = axs[0]
    for j, n in enumerate([2, 4, 8]):
        ax.step([0, 0, 1 / n, 1 / n, 1], [0, n, n, 0, 0],
                where="post", color=CATEG[j])
        ax.text(1 / n + 0.03, n - 0.4, f"n={n}", color=CATEG[j],
                fontsize=7)
    ax.set_title("(a) sobe", fontsize=8.5)
    ax.set_xlim(-0.02, 1)
    ax = axs[1]
    for j, n in enumerate([1, 3, 6]):
        ax.fill_between([n, n + 1], 0, 1, color=CATEG[j], alpha=0.5,
                        lw=0)
        ax.text(n + 0.5, 1.05, f"n={n}", color=CATEG[j], fontsize=7,
                ha="center")
    ax.set_xlim(0, 8)
    ax.set_ylim(0, 1.3)
    ax.set_title(r"(b) foge para $\infty$", fontsize=8.5)
    ax = axs[2]
    for j, n in enumerate([1, 3, 9]):
        ax.fill_between([0, n], 0, 1 / n, color=CATEG[j], alpha=0.45,
                        lw=0)
        ax.text(n - 0.2, 1 / n + 0.03, f"n={n}", color=CATEG[j],
                fontsize=7, ha="right")
    ax.set_xlim(0, 10)
    ax.set_ylim(0, 1.15)
    ax.set_title("(c) espalha", fontsize=8.5)
    for ax in axs:
        ax.set_xlabel(r"$x$")
        virgula(ax)
    salvar(fig, CAP, "massa_escapa")


def desigualdades_caudas():
    n, p = 100, 0.5
    a = np.arange(51, 91)
    exata = binom.sf(a - 1, n, p)
    markov = 50 / a
    cheb = 25 / (25 + (a - 50) ** 2)
    x = a / n
    kl = x * np.log(2 * x) + (1 - x) * np.log(2 * (1 - x))
    chern = np.exp(-n * kl)
    fig, ax = plt.subplots(figsize=(6.2, 2.8))
    ax.semilogy(a, markov, color=CATEG[3], label="Markov")
    ax.semilogy(a, cheb, color=CATEG[1], label="Chebyshev (Cantelli)")
    ax.semilogy(a, chern, color=CATEG[2], label="Chernoff")
    ax.semilogy(a, exata, color=COR["primaria"], lw=2.2,
                label="exata")
    for y, lab, c in [(markov[-1] * 2.5, "Markov", CATEG[3]),
                      (cheb[-1] / 2.5, "Chebyshev", CATEG[1]),
                      (chern[-1] * 3, "Chernoff", CATEG[2]),
                      (exata[-1] / 3, "exata", COR["primaria"])]:
        ax.text(91, y, lab, color=c, va="center", fontsize=7.5)
    ax.set_xlim(50, 98)
    ax.set_ylim(1e-18, 3)
    ax.set_xlabel(r"$a$")
    ax.set_ylabel(r"$\mathrm{P}(X\geq a)$ e cotas")
    ax.set_title(r"$X\sim\mathrm{Bin}(100,\,1/2)$", fontsize=9)
    salvar(fig, CAP, "desigualdades_caudas")


def jensen_corda():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    ax = axs[0]
    x = np.linspace(0.3, 3.2, 300)
    phi = lambda t: np.exp(0.8 * t) / 3  # noqa: E731
    ax.plot(x, phi(x), color=COR["primaria"])
    x1, x2, pr = 0.8, 2.8, 0.5
    m = pr * x1 + (1 - pr) * x2
    ax.plot([x1, x2], [phi(x1), phi(x2)], color=CATEG[1], lw=1.2)
    ax.plot([x1, x2], [phi(x1), phi(x2)], "o", color=CATEG[1], ms=4)
    ym = pr * phi(x1) + (1 - pr) * phi(x2)
    ax.plot([m], [ym], "s", color=CATEG[1], ms=5)
    ax.plot([m], [phi(m)], "o", color=COR["primaria"], ms=5)
    ax.vlines(m, phi(m), ym, color=COR["destaque"], ls=":")
    ax.text(m + 0.07, ym + 0.05, r"$\mathrm{E}\,\varphi(X)$",
            fontsize=8, color=CATEG[1])
    ax.text(m + 0.07, phi(m) - 0.25, r"$\varphi(\mathrm{E}X)$",
            fontsize=8, color=COR["primaria"])
    ax.set_xticks([x1, m, x2])
    ax.set_xticklabels([r"$x_1$", r"$\mathrm{E}X$", r"$x_2$"])
    ax.set_title("A corda fica acima da curva", fontsize=9)
    ax = axs[1]
    rng = np.random.default_rng(7)
    xs = rng.gamma(3, 0.5, 4000)
    ax.plot(x, phi(x), color=COR["primaria"])
    t0 = xs.mean()
    tang = phi(t0) + 0.8 * phi(t0) * (x - t0)
    ax.plot(x, tang, color=CATEG[2], lw=1.1)
    ax.text(0.35, phi(t0) + 0.8 * phi(t0) * (0.35 - t0) + 0.25,
            "reta de suporte", color=CATEG[2], fontsize=7.5)
    ax.axvline(t0, color=COR["destaque"], ls=":", lw=1)
    yv = phi(np.clip(xs, 0.3, 3.2))
    ax.scatter(np.clip(xs, 0.3, 3.2)[:250], yv[:250], s=4,
               color=CATEG[0], alpha=0.5)
    ax.set_title(r"$\varphi(x)\geq \varphi(\mathrm{E}X)"
                 r"+c\,(x-\mathrm{E}X)$", fontsize=9)
    ax.set_xlabel(r"$x$")
    for ax in axs:
        ax.set_ylim(-0.6, 4.4)
        ax.yaxis.set_major_formatter(VIRG)
    salvar(fig, CAP, "jensen_corda")


def sao_petersburgo():
    rng = np.random.default_rng(2027)
    n = 10 ** 6
    fig, ax = plt.subplots(figsize=(6.2, 2.7))
    idx = np.unique(np.logspace(0, 6, 400).astype(int))
    for j in range(5):
        k = rng.geometric(0.5, n)
        media = np.cumsum(2.0 ** k) / np.arange(1, n + 1)
        ax.plot(idx, media[idx - 1], color=CATEG[j], lw=1.1)
    ax.plot(idx, np.log2(idx), color=COR["cinza"], ls="--", lw=1.2)
    ax.text(2e5, np.log2(2e5) - 4.5, r"$\log_2 n$",
            color=COR["cinza"])
    ax.set_xscale("log")
    ax.set_ylim(0, 60)
    ax.set_xlabel("número de jogos $n$")
    ax.set_ylabel("prêmio médio")
    ax.set_title("São Petersburgo: cinco jogadores, médias que não "
                 "se estabilizam", fontsize=9)
    salvar(fig, CAP, "sao_petersburgo")


def cauchy_medias():
    rng = np.random.default_rng(11)
    n = 10 ** 5
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.5), sharey=True)
    idx = np.arange(1, n + 1)
    for j in range(4):
        z = rng.standard_normal(n)
        c = rng.standard_cauchy(n)
        axs[0].plot(idx, np.cumsum(z) / idx, color=CATEG[j], lw=0.9)
        axs[1].plot(idx, np.cumsum(c) / idx, color=CATEG[j], lw=0.9)
    axs[0].set_title(r"Normal: $\bar X_n\to 0$", fontsize=9)
    axs[1].set_title(r"Cauchy: $\bar X_n\sim\mathrm{Cauchy}$"
                     r" para todo $n$", fontsize=9)
    for ax in axs:
        ax.set_xscale("log")
        ax.set_ylim(-5, 5)
        ax.set_xlabel("$n$")
        ax.axhline(0, color=COR["cinza"], lw=0.6)
    axs[0].set_ylabel("média amostral")
    salvar(fig, CAP, "cauchy_medias")


def figurinhas():
    n = 980
    rng = np.random.default_rng(980)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    ax = axs[0]
    for j in range(3):
        seq = rng.integers(0, n, 14000)
        _, prim = np.unique(seq, return_index=True)
        tempos = np.sort(prim) + 1
        ax.step(tempos, np.arange(1, len(tempos) + 1), where="post",
                color=CATEG[j], lw=1)
    t = np.linspace(1, 14000, 400)
    ax.plot(t, n * (1 - np.exp(-t / n)), color=COR["cinza"], ls="--",
            lw=1)
    ax.axvline(n * sum(1 / k for k in range(1, n + 1)),
               color=COR["destaque"], ls=":", lw=1)
    ax.text(7450, 300, r"$nH_n\approx 7316$", color=COR["destaque"],
            fontsize=7.5)
    ax.set_xlabel("figurinhas compradas")
    ax.set_ylabel("figurinhas distintas")
    ax.set_title("Três colecionadores", fontsize=9)
    ax = axs[1]
    pk = (n - np.arange(1, n)) / n
    T = 1 + rng.geometric(pk, size=(20000, n - 1)).sum(axis=1)
    ax.hist(T, bins=60, density=True, color=CATEG[0], alpha=0.6,
            ec="white", lw=0.3)
    ax.axvline(T.mean(), color=COR["destaque"], ls=":", lw=1)
    ax.set_xlabel("$T$ (figurinhas até completar)")
    ax.set_title("Distribuição de $T$ (20 mil álbuns)", fontsize=9)
    ax.set_yticks([])
    salvar(fig, CAP, "figurinhas")


def hoeffding():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    ax = axs[0]
    ns = np.arange(10, 3001, 10)
    eps = 0.03
    exata = binom.cdf(np.ceil(ns * (0.5 - eps)), ns, 0.5) + \
        binom.sf(np.floor(ns * (0.5 + eps)) - 1, ns, 0.5)
    exata = np.minimum(exata, 1)
    ax.semilogy(ns, np.minimum(2 * np.exp(-2 * ns * eps ** 2), 1),
                color=CATEG[2], label="Hoeffding")
    ax.semilogy(ns, np.minimum(0.25 / (ns * eps ** 2), 1),
                color=CATEG[1], label="Chebyshev")
    ax.semilogy(ns, exata, color=COR["primaria"], lw=1.6,
                label="exata")
    ax.set_xlabel("$n$")
    ax.set_ylabel(r"$\mathrm{P}(|\bar X_n-1/2|\geq 0{,}03)$")
    ax.legend(fontsize=7.5)
    ax.set_ylim(1e-8, 1.5)
    ax = axs[1]
    e = np.linspace(0.005, 0.1, 200)
    d = 0.05
    ax.loglog(e, np.log(2 / d) / (2 * e ** 2), color=CATEG[2],
              label="Hoeffding")
    ax.loglog(e, 1 / (4 * e ** 2 * d), color=CATEG[1],
              label="Chebyshev")
    ax.loglog(e, 1.96 ** 2 / (4 * e ** 2), color=COR["primaria"],
              label="normal (TCL)")
    ax.set_xlabel(r"precisão $\varepsilon$")
    ax.set_ylabel(r"$n$ necessário ($\delta=0{,}05$)")
    ax.legend(fontsize=7.5)
    ax.xaxis.set_major_formatter(VIRG)
    salvar(fig, CAP, "hoeffding")


def carteira():
    s = 20
    d = np.arange(1, 61)
    fig, ax = plt.subplots(figsize=(6.2, 2.5))
    for j, r in enumerate([0, 0.3, 0.6]):
        dp = s * np.sqrt(1 / d + (1 - 1 / d) * r)
        ax.plot(d, dp, color=CATEG[j], marker="o", ms=2.5, lw=1)
        ax.text(61, dp[-1], rf"$\rho={r:g}$".replace(".", "{,}"),
                color=CATEG[j], va="center", fontsize=8)
        if r > 0:
            ax.axhline(s * np.sqrt(r), color=CATEG[j], lw=0.6, ls=":")
    ax.set_xlim(0, 68)
    ax.set_xlabel("número de ativos $d$")
    ax.set_ylabel("desvio-padrão (% a.a.)")
    ax.set_title("Diversificação: o risco cai até o piso "
                 r"$\sigma\sqrt{\rho}$", fontsize=9)
    salvar(fig, CAP, "carteira")


def utilidade():
    fig, ax = plt.subplots(figsize=(6.2, 2.7))
    w = np.linspace(30, 105, 400)
    ax.plot(w, np.log(w), color=COR["primaria"])
    a, b = 40.0, 100.0
    pr = 0.3
    ew = pr * a + (1 - pr) * b
    eu = pr * np.log(a) + (1 - pr) * np.log(b)
    ce = np.exp(eu)
    ax.plot([a, b], [np.log(a), np.log(b)], color=CATEG[1], lw=1)
    ax.plot([a, b], [np.log(a), np.log(b)], "o", color=CATEG[1], ms=4)
    ax.plot([ew], [eu], "s", color=CATEG[1], ms=5)
    ax.plot([ce], [eu], "o", color=CATEG[2], ms=5)
    ax.hlines(eu, ce, ew, color=COR["destaque"], lw=2)
    ax.vlines([ce, ew], 3.35, eu, color=COR["cinza"], ls=":", lw=0.8)
    ax.text((ce + ew) / 2, eu + 0.06, "prêmio de risco", ha="center",
            color=COR["destaque"], fontsize=8)
    ax.set_xticks([40, 60, 80, 100])
    ax.text(ce - 1, 3.42, f"EC = {ce:.1f}".replace(".", ","),
            ha="right", fontsize=7.5, color=CATEG[2])
    ax.text(ew + 1, 3.42, f"E W = {ew:.0f}", ha="left", fontsize=7.5,
            color=CATEG[1])
    ax.set_ylim(3.35, 4.75)
    ax.set_xlabel("riqueza $w$ (mil reais)")
    ax.set_ylabel(r"$u(w)=\log w$")
    ax.set_title("Utilidade côncava: o equivalente certo fica abaixo "
                 "da média", fontsize=9)
    ax.yaxis.set_major_formatter(VIRG)
    salvar(fig, CAP, "utilidade")


def pontos_fixos():
    rng = np.random.default_rng(52)
    n, R = 52, 40000
    perms = np.argsort(rng.random((R, n)), axis=1)
    fx = (perms == np.arange(n)).sum(axis=1)
    k = np.arange(0, 8)
    freq = np.array([(fx == j).mean() for j in k])
    from scipy.stats import poisson
    fig, ax = plt.subplots(figsize=(6.2, 2.4))
    ax.bar(k - 0.18, freq, width=0.36, color=CATEG[0],
           label="simulação (52 cartas)")
    ax.bar(k + 0.18, poisson.pmf(k, 1), width=0.36, color=CATEG[1],
           label=r"$\mathrm{Poi}(1)$")
    ax.set_xlabel("número de pontos fixos")
    ax.set_ylabel("probabilidade")
    ax.legend(fontsize=8)
    ax.yaxis.set_major_formatter(VIRG)
    salvar(fig, CAP, "pontos_fixos")


if __name__ == "__main__":
    riemann_lebesgue()
    funcoes_simples()
    media_area_fda()
    massa_escapa()
    desigualdades_caudas()
    jensen_corda()
    sao_petersburgo()
    cauchy_medias()
    figurinhas()
    hoeffding()
    carteira()
    utilidade()
    pontos_fixos()
