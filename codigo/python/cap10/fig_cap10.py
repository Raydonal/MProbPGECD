"""Figuras do Capítulo 10: convergência e leis dos grandes números."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
import matplotlib.pyplot as plt  # noqa: E402
from matplotlib.ticker import FuncFormatter  # noqa: E402
from scipy.stats import binom  # noqa: E402
from comum.estilo_livro import (  # noqa
    COR, CATEG, aplicar_estilo, salvar)

aplicar_estilo()
plt.rcParams["savefig.dpi"] = 300
CAP = "cap10"
CINZA = "#9AA5B1"


def virgula(casas=1):
    def fmt(v, _):
        return f"{v:.{casas}f}".replace(".", ",")
    return FuncFormatter(fmt)


def lgn_funil():
    rng = np.random.default_rng(10)
    N, R = 10000, 60
    n = np.arange(1, N + 1)
    x = rng.random((R, N)) < 0.5
    m = np.cumsum(x, axis=1) / n
    fig, ax = plt.subplots(figsize=(6.2, 2.8))
    for r in range(R):
        ax.plot(n, m[r], color=CINZA, lw=0.4, alpha=0.6,
                rasterized=True)
    for r, c in zip(range(3), CATEG):
        ax.plot(n, m[r], color=c, lw=1.1)
    env = 0.5 / np.sqrt(n)
    ax.plot(n, 0.5 + 2 * env, color=COR["primaria"], ls="--", lw=1)
    ax.plot(n, 0.5 - 2 * env, color=COR["primaria"], ls="--", lw=1)
    ax.axhline(0.5, color="k", lw=0.8)
    ax.set_xscale("log")
    ax.set_ylim(0, 1)
    ax.set_xlabel("número de lançamentos $n$ (escala log)")
    ax.set_ylabel(r"$\bar X_n = S_n/n$")
    ax.yaxis.set_major_formatter(virgula(2))
    ax.text(12, 0.86, r"$1/2 \pm 2\sigma/\sqrt{n}$",
            color=COR["primaria"], fontsize=9)
    salvar(fig, CAP, "lgn_funil")


def soma_vs_media():
    rng = np.random.default_rng(11)
    N, R = 10000, 25
    n = np.arange(1, N + 1)
    x = rng.random((R, N)) < 0.5
    S = np.cumsum(x, axis=1)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    for r in range(R):
        c = CATEG[r] if r < 3 else CINZA
        lw = 1.0 if r < 3 else 0.5
        axs[0].plot(n, S[r] - n / 2, color=c, lw=lw, rasterized=True)
        axs[1].plot(n, S[r] / n - 0.5, color=c, lw=lw,
                    rasterized=True)
    for s in (1, -1):
        axs[0].plot(n, s * np.sqrt(n), color=COR["primaria"], ls="--",
                    lw=1)
    axs[0].set_title(r"$S_n - n/2$: espalha como $\sqrt{n}$")
    axs[1].set_title(r"$S_n/n - 1/2$: vai a zero")
    axs[1].set_ylim(-0.1, 0.1)
    axs[1].yaxis.set_major_formatter(virgula(2))
    for ax in axs:
        ax.axhline(0, color="k", lw=0.7)
        ax.set_xlabel("$n$")
    fig.tight_layout()
    salvar(fig, CAP, "soma_vs_media")


def borel_cantelli():
    rng = np.random.default_rng(12)
    N, R = 100000, 12
    n = np.arange(1, N + 1)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.5), sharey=True)
    tA = r"$P(A_n) = 1/n$: $\sum = \infty$"
    tB = r"$P(B_n) = n^{-1{,}3}$: $\sum < \infty$"
    for ax, pot, tit, c in [(axs[0], 1, tA, CATEG[0]),
                            (axs[1], 1.3, tB, CATEG[1])]:
        for r in range(R):
            u = rng.random(N)
            oc = n[u < 1 / n**pot]
            ax.plot(oc, np.full(len(oc), r + 1), "|", color=c, ms=7,
                    mew=1.2)
            ax.axhline(r + 1, color="#E3E8EE", lw=0.5, zorder=0)
        ax.set_xscale("log")
        ax.set_xlim(0.8, 1.3 * N)
        ax.set_title(tit)
        ax.set_xlabel("$n$ (escala log)")
        ax.grid(False)
    axs[0].set_ylabel(r"trajetória ($\omega$)")
    axs[0].set_yticks(range(1, R + 1, 2))
    fig.tight_layout()
    salvar(fig, CAP, "borel_cantelli")


def maquina_escrever():
    w = 0.3
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.7),
                            gridspec_kw={"width_ratios": [1, 1.5]})
    ax = axs[0]
    k = 0
    for m in range(4):
        for i in range(2**m):
            k += 1
            ativo = i / 2**m <= w < (i + 1) / 2**m
            c = CATEG[1] if ativo else CATEG[0]
            ax.plot([i / 2**m, (i + 1) / 2**m], [k, k], color=c,
                    lw=3 if ativo else 2, solid_capstyle="butt")
    ax.axvline(w, color=CATEG[1], ls="--", lw=0.9)
    ax.text(w + 0.02, 15.6, r"$\omega = 0{,}3$", color=CATEG[1],
            fontsize=8)
    ax.invert_yaxis()
    ax.set_ylim(16.5, 0.3)
    ax.set_ylabel("$n$")
    ax.set_xlabel(r"$\Omega = [0,1]$")
    ax.set_title(r"intervalos $I_n$ (um bloco por $m$)")
    ax.xaxis.set_major_formatter(virgula(1))
    ax.grid(False)
    ax = axs[1]
    nn = np.arange(1, 2**8)
    m = np.floor(np.log2(nn)).astype(int)
    i = nn - 2**m
    y = ((i / 2.0**m <= w) & (w < (i + 1) / 2.0**m)).astype(float)
    ax.vlines(nn[y == 1], 0, 1, color=CATEG[1], lw=1.4)
    ax.plot(nn[y == 1], y[y == 1], "o", color=CATEG[1], ms=4)
    ax.step(nn, 2.0**-m, where="post", color=CATEG[0], lw=1.3)
    ax.text(150, 0.12, r"$P(Y_n=1)=2^{-m}\to 0$", color=CATEG[0],
            fontsize=8)
    ax.text(40, 0.88,
            r"$Y_n(\omega)=1$ uma vez por bloco, para sempre",
            color=CATEG[1], fontsize=8)
    ax.set_ylim(-0.05, 1.12)
    ax.set_xlabel("$n$")
    ax.yaxis.set_major_formatter(virgula(1))
    ax.set_title(r"a trajetória de um $\omega$ fixo")
    fig.tight_layout()
    salvar(fig, CAP, "maquina_escrever")


def massa_escapa():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    ax = axs[0]
    for j, n in enumerate([1, 2, 4, 8]):
        ax.fill_between([0, 1 / n], [n, n], color=CATEG[j],
                        alpha=0.25,
                        lw=0)
        ax.plot([0, 1 / n, 1 / n, 1], [n, n, 0, 0], color=CATEG[j],
                lw=1.3, label=f"$n={n}$")
    ax.legend(fontsize=7)
    ax.set_xlabel(r"$\omega$")
    ax.set_title(r"$Z_n = n\,\mathbf{1}_{(0,1/n)}$: área 1")
    ax.xaxis.set_major_formatter(virgula(1))
    ax = axs[1]
    nn = np.arange(1, 41)
    for j, w in enumerate([0.03, 0.08, 0.2]):
        z = nn * (w < 1 / nn)
        ax.plot(nn, z, "-o", ms=2.5, lw=1, color=CATEG[j],
                label=rf"$\omega={w}$".replace(".", "{,}"))
    ax.axhline(1, color=COR["primaria"], ls="--", lw=1)
    ax.text(28, 2.5, r"$E Z_n = 1$", color=COR["primaria"],
            fontsize=8)
    ax.legend(fontsize=7)
    ax.set_xlabel("$n$")
    ax.set_title(r"cada $Z_n(\omega)$ zera de vez")
    fig.tight_layout()
    salvar(fig, CAP, "massa_escapa")


def cauchy_media():
    rng = np.random.default_rng(14)
    N = 100000
    n = np.arange(1, N + 1)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6), sharey=True)
    for j in range(4):
        z = rng.standard_normal(N)
        c = rng.standard_cauchy(N)
        axs[0].plot(n, np.cumsum(z) / n, color=CATEG[j], lw=0.9,
                    rasterized=True)
        axs[1].plot(n, np.cumsum(c) / n, color=CATEG[j], lw=0.9,
                    rasterized=True)
    axs[0].set_title("normal: a média se estabiliza")
    axs[1].set_title("Cauchy: saltos para sempre")
    for ax in axs:
        ax.set_xscale("log")
        ax.axhline(0, color="k", lw=0.7)
        ax.set_xlabel("$n$ (escala log)")
        ax.set_ylim(-4, 4)
    axs[0].set_ylabel(r"$\bar X_n$")
    fig.tight_layout()
    salvar(fig, CAP, "cauchy_media")


def glivenko_cantelli():
    rng = np.random.default_rng(15)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    ax = axs[0]
    t = np.linspace(0, 4, 400)
    ax.plot(t, 1 - np.exp(-t), color="k", lw=1.6,
            label="$F$ verdadeira")
    for j, n in enumerate([10, 100, 1000]):
        x = np.sort(rng.exponential(size=n))
        ax.step(np.r_[0, x], np.arange(n + 1) / n, where="post",
                color=CATEG[j], lw=0.9, label=f"$F_n$, $n={n}$")
    ax.set_xlim(0, 4)
    ax.legend(fontsize=7, loc="lower right")
    ax.yaxis.set_major_formatter(virgula(1))
    ax.set_title("fda empírica se cola em $F$")
    ax = axs[1]
    ns = np.unique(np.logspace(1, 5, 25).astype(int))
    for r in range(20):
        x = rng.exponential(size=ns[-1])
        D = []
        for n in ns:
            xs = np.sort(x[:n])
            F = 1 - np.exp(-xs)
            i = np.arange(1, n + 1)
            D.append(max(np.max(i / n - F), np.max(F - (i - 1) / n)))
        ax.plot(ns, D, color=CINZA, lw=0.6)
    ax.plot(ns, 0.87 / np.sqrt(ns), color=CATEG[1], lw=1.4,
            label=r"$0{,}87/\sqrt{n}$")
    ax.set_xscale("log")
    ax.set_yscale("log")
    ax.set_xlabel("$n$")
    ax.set_title(r"$D_n=\sup_x |F_n(x)-F(x)|$")
    ax.legend(fontsize=7)
    fig.tight_layout()
    salvar(fig, CAP, "glivenko_cantelli")


def monte_carlo_erro():
    rng = np.random.default_rng(16)
    d = 10
    ns = np.unique(np.logspace(1, 5, 17).astype(int))
    R = 60
    err = np.zeros((R, len(ns)))
    for r in range(R):
        U = rng.random((ns[-1], d))
        f = np.prod(np.pi / 2 * np.sin(np.pi * U), axis=1)
        cm = np.cumsum(f)
        err[r] = np.abs(cm[ns - 1] / ns - 1)
    fig, ax = plt.subplots(figsize=(6.2, 2.7))
    for r in range(R):
        ax.plot(ns, err[r], color=CINZA, lw=0.4, alpha=0.6)
    rmse = np.sqrt(np.mean(err**2, axis=0))
    ax.plot(ns, rmse, color=CATEG[0], lw=1.8,
            label="Monte Carlo (REQM)")
    sig = np.sqrt((np.pi**2 / 8)**d - 1)
    ax.plot(ns, sig / np.sqrt(ns), color=CATEG[0], ls="--", lw=1,
            label=r"$\sigma/\sqrt{n}$")
    pts, eg = [], []
    for m in range(2, 6):
        t = (np.arange(m) + 0.5) / m
        pts.append(m**d)
        eg.append(abs(np.mean(np.pi / 2 * np.sin(np.pi * t))**d - 1))
    ax.plot(pts, eg, "s-", color=CATEG[1], ms=5, lw=1.4,
            label=r"ponto médio, $m^{10}$ pontos")
    ax.set_xscale("log")
    ax.set_yscale("log")
    ax.set_xlabel("número de avaliações de $f$")
    ax.set_ylabel("erro absoluto")
    ax.set_xlim(8, 2e7)
    ax.legend(fontsize=7, loc="lower left")
    salvar(fig, CAP, "monte_carlo_erro")


def bernstein():
    def f(t):
        osc = 0.25 * np.sin(6 * np.pi * t) * (t > 0.5)
        return np.abs(t - 0.5) + osc
    x = np.linspace(0, 1, 501)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6),
                            gridspec_kw={"width_ratios": [1.4, 1]})
    ax = axs[0]
    ax.plot(x, f(x), color="k", lw=1.6, label="$f$")
    for j, n in enumerate([5, 25, 200]):
        k = np.arange(n + 1)
        B = binom.pmf(k[None, :], n, x[:, None]) @ f(k / n)
        ax.plot(x, B, color=CATEG[j], lw=1.1, label=f"$B_{{{n}}}f$")
    ax.legend(fontsize=7, ncol=2)
    ax.xaxis.set_major_formatter(virgula(1))
    ax.yaxis.set_major_formatter(virgula(1))
    ax.set_title("polinômios de Bernstein")
    ax = axs[1]
    ns = np.unique(np.logspace(0.5, 3.5, 14).astype(int))
    e = []
    for n in ns:
        k = np.arange(n + 1)
        B = binom.pmf(k[None, :], n, x[:, None]) @ f(k / n)
        e.append(np.max(np.abs(B - f(x))))
    ax.plot(ns, e, "o-", color=CATEG[0], ms=3, lw=1.2)
    ax.set_xscale("log")
    ax.set_yscale("log")
    ax.set_xlabel("$n$")
    ax.set_title(r"$\sup_x |B_nf(x)-f(x)|$")
    fig.tight_layout()
    salvar(fig, CAP, "bernstein")


def numeros_normais():
    rng = np.random.default_rng(17)
    N = 20000
    aleat = rng.integers(0, 10, N)
    champ = np.array([int(c) for c in
                      "".join(str(k) for k in range(1, 6000))][:N])
    um7 = np.array([int(c) for c in ("142857" * (N // 6 + 1))[:N]])
    n = np.arange(1, N + 1)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    ax = axs[0]
    for (nome, dig), c in zip([("sorteado", aleat),
                               ("Champernowne", champ),
                               ("1/7", um7)], CATEG):
        ax.plot(n, np.cumsum(dig == 1) / n, color=c, lw=1, label=nome)
    ax.axhline(0.1, color="k", lw=0.7)
    ax.set_xscale("log")
    ax.set_ylim(0, 0.4)
    ax.yaxis.set_major_formatter(virgula(1))
    ax.set_xlabel("$n$ dígitos")
    ax.set_title("frequência do dígito 1")
    ax.legend(fontsize=7)
    ax = axs[1]
    freq = [np.mean(aleat == k) for k in range(10)]
    ax.bar(range(10), freq, color=CATEG[0], width=0.7)
    ax.axhline(0.1, color="k", lw=0.8)
    ax.set_xticks(range(10))
    ax.yaxis.set_major_formatter(virgula(2))
    ax.set_xlabel("dígito")
    ax.set_title(f"número sorteado: {N} dígitos")
    fig.tight_layout()
    salvar(fig, CAP, "numeros_normais")


def roleta():
    rng = np.random.default_rng(18)
    N, R = 100000, 20
    n = np.arange(1, N + 1)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    for r in range(R):
        luc = np.where(rng.random(N) < 18 / 37, -1, 1)
        S = np.cumsum(luc)
        c = CATEG[0] if r == 0 else CINZA
        axs[0].plot(n, S, color=c, lw=0.6 if r else 1.1,
                    rasterized=True)
        axs[1].plot(n, S / n, color=c, lw=0.6 if r else 1.1,
                    rasterized=True)
    axs[0].plot(n, n / 37, color=CATEG[1], lw=1.4, label="$n/37$")
    axs[0].legend(fontsize=7)
    axs[0].set_title("lucro acumulado da casa")
    axs[1].axhline(1 / 37, color=CATEG[1], lw=1.4)
    axs[1].set_xscale("log")
    axs[1].set_ylim(-0.1, 0.15)
    axs[1].yaxis.set_major_formatter(virgula(2))
    axs[1].set_title("lucro por ficha: $S_n/n \\to 1/37$")
    for ax in axs:
        ax.set_xlabel("fichas apostadas $n$")
    fig.tight_layout()
    salvar(fig, CAP, "roleta")


def seguro():
    rng = np.random.default_rng(19)
    p, media, R = 0.02, 10000.0, 20000
    fig, axs = plt.subplots(1, 3, figsize=(6.2, 2.3), sharey=False)
    for ax, N, c in zip(axs, [100, 1000, 10000], CATEG):
        k = rng.binomial(N, p, R)
        tot = np.where(k > 0, rng.gamma(np.maximum(k, 1), media), 0)
        L = tot / N
        ax.hist(L, bins=np.linspace(0, 700, 71), color=c,
                density=True)
        ax.axvline(220, color="k", lw=1)
        ax.set_title(f"$N = {N}$: ruína {np.mean(L > 220):.0%}"
                     .replace(".", ","), fontsize=9)
        ax.set_yticks([])
        ax.set_xlabel("perda média por apólice")
    axs[0].text(235, axs[0].get_ylim()[1] * 0.8, "prêmio", fontsize=7)
    fig.tight_layout()
    salvar(fig, CAP, "seguro")


def risco_empirico():
    rng = np.random.default_rng(20)
    th = np.linspace(0, 1, 501)
    fig, ax = plt.subplots(figsize=(6.2, 2.6))
    ax.plot(th, 0.2 + 0.6 * np.abs(th - 0.3), color="k", lw=1.8,
            label=r"risco $R(\theta)$")
    for j, n in enumerate([50, 500, 5000]):
        x = rng.random(n)
        y = (x > 0.3) != (rng.random(n) < 0.2)
        Rn = np.array([np.mean((x > t) != y) for t in th])
        ax.plot(th, Rn, color=CATEG[j], lw=0.9,
                label=rf"$\hat R_n(\theta)$, $n={n}$")
        jm = np.argmin(Rn)
        ax.plot(th[jm], Rn[jm], "o", color=CATEG[j], ms=5)
    ax.set_xlabel(r"limiar $\theta$")
    ax.xaxis.set_major_formatter(virgula(1))
    ax.yaxis.set_major_formatter(virgula(1))
    ax.legend(fontsize=7)
    salvar(fig, CAP, "risco_empirico")


if __name__ == "__main__":
    for fn in [lgn_funil, soma_vs_media, borel_cantelli,
               maquina_escrever, massa_escapa, cauchy_media,
               glivenko_cantelli,
               monte_carlo_erro, bernstein, numeros_normais, roleta,
               seguro, risco_empirico]:
        fn()
