"""Cap. 9: Figuras do capítulo Esperança condicional."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
import matplotlib.pyplot as plt  # noqa: E402
from matplotlib.patches import Circle, Rectangle, Wedge  # noqa: E402
from matplotlib.ticker import FuncFormatter  # noqa: E402
from scipy.stats import binom, norm  # noqa: E402
from comum.estilo_livro import (  # noqa: E402
    COR, CATEG, aplicar_estilo, salvar)

aplicar_estilo()
CAP = "cap09"
virgula = FuncFormatter(lambda v, _: f"{v:g}".replace(".", ","))


def eixos_virgula(ax):
    ax.xaxis.set_major_formatter(virgula)
    ax.yaxis.set_major_formatter(virgula)


# --------------------------------------------------------------------
def particoes():
    """E[X|G] em partições diádicas cada vez mais finas."""
    def X(w):
        return 2 * w + 0.6 * np.sin(4 * np.pi * w)
    w = np.linspace(0, 1, 801)
    fig, axs = plt.subplots(1, 4, figsize=(6.4, 2.0), sharey=True)
    for ax, m in zip(axs, [1, 2, 4, 16]):
        for j in range(m):
            a, b = j / m, (j + 1) / m
            if j % 2 == 0:
                ax.axvspan(a, b, color=COR["fundo"], lw=0)
            ww = np.linspace(a, b, 400)
            ax.hlines(X(ww).mean(), a, b, color=COR["destaque"], lw=2)
        ax.plot(w, X(w), color=COR["cinza"], lw=0.9)
        ax.set_title(f"{m} célula" + ("s" if m > 1 else ""),
                     fontsize=8)
        ax.set_xticks([0, 0.5, 1])
        ax.set_xlabel(r"$\omega$")
        eixos_virgula(ax)
        ax.grid(False)
    axs[0].plot([], [], color=COR["cinza"], lw=0.9,
                label=r"$X(\omega)$")
    axs[0].plot([], [], color=COR["destaque"], lw=2,
                label=r"$E[X\,|\,\mathcal{G}]$")
    axs[0].legend(loc="upper left", fontsize=7)
    fig.tight_layout(w_pad=0.6)
    salvar(fig, CAP, "particoes")


# --------------------------------------------------------------------
def regressao_normal():
    """Normal bivariada: E[Y|X], E[X|Y] e densidades f(y|x)."""
    rng = np.random.default_rng(9)
    rho, n = 0.7, 1500
    x = rng.standard_normal(n)
    y = rho * x + np.sqrt(1 - rho**2) * rng.standard_normal(n)
    fig, axs = plt.subplots(1, 2, figsize=(6.4, 2.9))
    ax = axs[0]
    ax.scatter(x, y, s=3, color=CATEG[0], alpha=0.35, lw=0)
    t = np.linspace(-3.2, 3.2, 10)
    ax.plot(t, rho * t, color=COR["destaque"], lw=2,
            label=r"$E[Y|X=x]=\rho x$")
    ax.plot(rho * t, t, color=COR["secundaria"], lw=2, ls="--",
            label=r"$E[X|Y=y]=\rho y$")
    ax.plot(t, t, color=COR["cinza"], lw=0.8, ls=":",
            label="reta $y=x$")
    ax.set_xlim(-3.2, 3.2)
    ax.set_ylim(-3.2, 3.2)
    ax.set_aspect("equal")
    ax.set_xlabel("$x$")
    ax.set_ylabel("$y$")
    ax.legend(fontsize=6.5, loc="upper left")
    ax = axs[1]
    yy = np.linspace(-3.2, 3.2, 300)
    s = np.sqrt(1 - rho**2)
    for k, x0 in enumerate([-1.5, 0.0, 1.5]):
        ax.plot(yy, norm.pdf(yy, rho * x0, s), color=CATEG[k],
                label=f"$x={x0:g}$".replace(".", "{,}"))
        ax.axvline(rho * x0, color=CATEG[k], lw=0.7, ls=":")
    ax.plot(yy, norm.pdf(yy), color=COR["cinza"], lw=1, ls="--",
            label="marginal de $Y$")
    ax.set_xlabel("$y$")
    ax.set_title(r"densidade condicional $f_{Y|X}(y\,|\,x)$",
                 fontsize=8)
    ax.legend(fontsize=6.5)
    eixos_virgula(ax)
    fig.tight_layout()
    salvar(fig, CAP, "regressao_normal")


# --------------------------------------------------------------------
def min_max():
    """E[U|V] = V/2 para o mínimo e o máximo de duas uniformes."""
    rng = np.random.default_rng(3)
    a = rng.random((2500, 2))
    U, V = a.min(axis=1), a.max(axis=1)
    fig, ax = plt.subplots(figsize=(3.4, 2.8))
    ax.scatter(V, U, s=3, color=CATEG[0], alpha=0.35, lw=0)
    v = np.linspace(0, 1, 50)
    ax.plot(v, v / 2, color=COR["destaque"], lw=2,
            label=r"$E[U|V=v]=v/2$")
    cortes = np.linspace(0, 1, 11)
    c = (cortes[:-1] + cortes[1:]) / 2
    m = [U[(V >= a0) & (V < b0)].mean()
         for a0, b0 in zip(cortes[:-1], cortes[1:])]
    ax.plot(c, m, "o", color=COR["primaria"], ms=4,
            label="médias por faixa de $V$")
    ax.plot(v, v, color=COR["cinza"], lw=0.8, ls=":")
    ax.set_xlabel("$V=\\max$")
    ax.set_ylabel("$U=\\min$")
    ax.legend(fontsize=7, loc="upper left")
    eixos_virgula(ax)
    salvar(fig, CAP, "min_max")


# --------------------------------------------------------------------
def variancia_total():
    """Variância dentro e entre classes."""
    rng = np.random.default_rng(5)
    nomes = ["jovem", "adulto", "sênior"]
    medias = [3.0, 1.6, 2.1]
    dps = [1.1, 0.6, 0.8]
    ns = [60, 150, 90]
    fig, axs = plt.subplots(1, 2, figsize=(6.4, 2.6),
                            gridspec_kw={"width_ratios": [2.2, 1]})
    ax = axs[0]
    todos = []
    for k in range(3):
        y = rng.normal(medias[k], dps[k], ns[k])
        todos.append(y)
        xs = k + rng.uniform(-0.22, 0.22, ns[k])
        ax.scatter(xs, y, s=5, color=CATEG[k], alpha=0.5, lw=0)
        ax.hlines(y.mean(), k - 0.32, k + 0.32, color=CATEG[k],
                  lw=2.4)
    geral = np.concatenate(todos).mean()
    ax.axhline(geral, color=COR["cinza"], ls="--", lw=1)
    ax.text(2.45, geral, r"$E[X]$", va="center", fontsize=8,
            color=COR["cinza"])
    ax.annotate("", xy=(0.4, todos[0].mean()), xytext=(0.4, geral),
                arrowprops=dict(arrowstyle="<->", color="black",
                                lw=0.8))
    ax.text(0.45, (todos[0].mean() + geral) / 2, "entre", fontsize=7)
    y0 = todos[1].mean()
    ax.annotate("", xy=(1.42, y0 + 0.6), xytext=(1.42, y0 - 0.6),
                arrowprops=dict(arrowstyle="<->", color="black",
                                lw=0.8))
    ax.text(1.47, y0, "dentro", fontsize=7, va="center")
    ax.set_xticks(range(3))
    ax.set_xticklabels(nomes)
    ax.set_xlim(-0.5, 2.8)
    ax.set_ylabel("custo anual (R$ mil)")
    ax.grid(axis="x", visible=False)
    tudo = np.concatenate(todos)
    grupo = np.concatenate([np.full(ns[k], todos[k].mean())
                            for k in range(3)])
    vt = tudo.var()
    ve = grupo.var()
    ax = axs[1]
    ax.bar([0], [vt - ve], color=CATEG[0], width=0.5,
           label=r"$E[\mathrm{Var}(X|G)]$")
    ax.bar([0], [ve], bottom=[vt - ve], color=CATEG[1], width=0.5,
           label=r"$\mathrm{Var}(E[X|G])$")
    ax.set_xlim(-0.6, 0.6)
    ax.set_xticks([0])
    ax.set_xticklabels([r"$\mathrm{Var}(X)$"])
    ax.legend(fontsize=6.5, loc="upper center",
              bbox_to_anchor=(0.5, 1.22))
    ax.yaxis.set_major_formatter(virgula)
    ax.grid(axis="x", visible=False)
    fig.tight_layout()
    salvar(fig, CAP, "variancia_total")


# --------------------------------------------------------------------
def borel_kolmogorov():
    """Dois condicionamentos ao mesmo diâmetro do disco."""
    rng = np.random.default_rng(7)
    n = 600000
    r = np.sqrt(rng.random(n))
    th = 2 * np.pi * rng.random(n)
    X, Y = r * np.cos(th), r * np.sin(th)
    eps = 0.03
    faixa = np.abs(Y) < eps
    setor = np.abs(np.sin(th)) < np.sin(eps)
    fig, axs = plt.subplots(1, 3, figsize=(6.4, 2.2),
                            gridspec_kw={"width_ratios": [1, 1, 1.5]})
    for ax, tipo in zip(axs[:2], ["faixa", "setor"]):
        ax.add_patch(Circle((0, 0), 1, fill=False,
                            color=COR["cinza"]))
        if tipo == "faixa":
            ax.add_patch(Rectangle((-1, -0.08), 2, 0.16,
                                   color=CATEG[0], alpha=0.6, lw=0))
            ax.set_title(r"faixa $|Y|<\varepsilon$", fontsize=8)
        else:
            for c in [0, 180]:
                ax.add_patch(Wedge((0, 0), 1, c - 8, c + 8,
                                   color=CATEG[1], alpha=0.6, lw=0))
            ax.set_title(r"setor $|\Theta|<\varepsilon$", fontsize=8)
        ax.plot([-1, 1], [0, 0], color="black", lw=0.8)
        ax.set_xlim(-1.1, 1.1)
        ax.set_ylim(-1.1, 1.1)
        ax.set_aspect("equal")
        ax.axis("off")
    ax = axs[2]
    b = np.linspace(-1, 1, 31)
    ax.hist(X[faixa], bins=b, density=True, color=CATEG[0], alpha=0.5,
            label="dada a faixa")
    ax.hist(X[setor], bins=b, density=True, color=CATEG[1], alpha=0.5,
            label="dado o setor")
    t = np.linspace(-1, 1, 201)
    ax.plot(t, np.full_like(t, 0.5), color=CATEG[0], lw=1.6)
    ax.plot(t, np.abs(t), color=CATEG[1], lw=1.6)
    ax.set_xlabel("$X$")
    ax.set_title("densidade de $X$ \"dado $Y=0$\"", fontsize=8)
    ax.legend(fontsize=6.5, loc="upper center")
    ax.set_ylim(0, 1.25)
    eixos_virgula(ax)
    fig.tight_layout()
    salvar(fig, CAP, "borel_kolmogorov")


# --------------------------------------------------------------------
def martingais():
    """Passeio justo, urna de Pólya e razão de verossimilhança."""
    rng = np.random.default_rng(11)
    fig, axs = plt.subplots(1, 3, figsize=(6.4, 2.3))
    ax = axs[0]
    for k in range(5):
        s = np.concatenate([[0], np.cumsum(rng.choice([-1, 1], 200))])
        ax.plot(s, color=CATEG[k], lw=0.9)
    ax.axhline(0, color=COR["cinza"], lw=0.8, ls="--")
    ax.set_title("passeio justo $S_n$", fontsize=8)
    ax.set_xlabel("$n$")
    ax = axs[1]
    for k in range(5):
        v, tot, traj = 1.0, 2.0, [0.5]
        for _ in range(400):
            v += rng.random() < v / tot
            tot += 1
            traj.append(v / tot)
        ax.plot(traj, color=CATEG[k], lw=0.9)
    ax.set_ylim(0, 1)
    ax.set_title("urna de Pólya $M_n$", fontsize=8)
    ax.set_xlabel("$n$")
    ax.yaxis.set_major_formatter(virgula)
    ax = axs[2]
    th = 0.5
    for k in range(5):
        z = rng.standard_normal(60)
        t = np.arange(61)
        L = np.exp(np.concatenate([[0], th * np.cumsum(z)]) -
                   t * th**2 / 2)
        ax.plot(t, L, color=CATEG[k], lw=0.9)
    ax.set_yscale("log")
    ax.axhline(1, color=COR["cinza"], lw=0.8, ls="--")
    ax.set_title("razão de verossimilhança $L_n$", fontsize=8)
    ax.set_xlabel("$n$")
    ax.yaxis.set_major_formatter(virgula)
    fig.tight_layout()
    salvar(fig, CAP, "martingais")


# --------------------------------------------------------------------
def previsao_sequencial():
    """Saldo e probabilidade de vitória durante três partidas."""
    rng = np.random.default_rng(21)
    T = 101
    fig, axs = plt.subplots(2, 1, figsize=(6.2, 3.4), sharex=True,
                            gridspec_kw={"height_ratios": [1, 1.2]})
    for k in range(3):
        D = np.concatenate([[0], np.cumsum(rng.choice([-1, 1], T))])
        t = np.arange(T + 1)
        kk = T - t
        p = 1 - binom.cdf(np.floor((kk - D) / 2), kk, 0.5)
        axs[0].step(t, D, where="post", color=CATEG[k], lw=1)
        axs[1].plot(t, p, color=CATEG[k], lw=1.2)
    axs[0].axhline(0, color=COR["cinza"], lw=0.8, ls="--")
    axs[0].set_ylabel("saldo $D_t$")
    axs[1].axhline(0.5, color=COR["cinza"], lw=0.8, ls="--")
    axs[1].set_ylabel("$p_t=P(\\mathrm{vitória}|\\mathcal{F}_t)$")
    axs[1].set_xlabel("posse $t$")
    axs[1].set_ylim(-0.02, 1.02)
    axs[1].yaxis.set_major_formatter(virgula)
    fig.tight_layout()
    salvar(fig, CAP, "previsao_sequencial")


# --------------------------------------------------------------------
def previsao_ml():
    """Estimador por partição de E[Y|X] e o EQM em função de k."""
    rng = np.random.default_rng(4)
    n, sigma = 400, 0.5
    x = rng.random(n)
    y = np.sin(2 * np.pi * x) + sigma * rng.standard_normal(n)
    fig, axs = plt.subplots(1, 2, figsize=(6.4, 2.6))
    ax = axs[0]
    ax.scatter(x, y, s=4, color=COR["cinza"], alpha=0.4, lw=0)
    t = np.linspace(0, 1, 300)
    ax.plot(t, np.sin(2 * np.pi * t), color=COR["primaria"], lw=1.8,
            label="$E[Y|X=x]$")
    b = np.polyfit(x, y, 1)
    ax.plot(t, np.polyval(b, t), color=CATEG[2], lw=1.4,
            label="reta de MQ")
    k = 10
    for j in range(k):
        s = (x >= j / k) & (x < (j + 1) / k)
        ax.hlines(y[s].mean(), j / k, (j + 1) / k,
                  color=COR["destaque"], lw=2,
                  label="partição, $k=10$" if j == 0 else None)
    ax.set_xlabel("$x$")
    ax.set_ylabel("$y$")
    ax.legend(fontsize=6.5, loc="upper right")
    eixos_virgula(ax)
    ax = axs[1]
    ks = np.unique(np.round(np.logspace(0, 2.5, 25)).astype(int))
    rep = 200
    eq = np.zeros(len(ks))
    for _ in range(rep):
        x = rng.random(n)
        y = np.sin(2 * np.pi * x) + sigma * rng.standard_normal(n)
        xv = rng.random(2000)
        yv = (np.sin(2 * np.pi * xv)
              + sigma * rng.standard_normal(2000))
        for i, k in enumerate(ks):
            c = np.floor(k * x).astype(int)
            soma = np.bincount(c, weights=y, minlength=k)
            cont = np.bincount(c, minlength=k)
            med = np.where(cont > 0, soma / np.maximum(cont, 1),
                           y.mean())
            cv = np.floor(k * xv).astype(int)
            eq[i] += np.mean((yv - med[cv])**2)
    ax.plot(ks, eq / rep, "o-", color=COR["destaque"], ms=3)
    ax.axhline(sigma**2, color=COR["primaria"], ls="--", lw=1)
    ax.text(1.1, sigma**2 + 0.01, "EQM de $E[Y|X]$", fontsize=7,
            color=COR["primaria"], va="bottom")
    ax.set_xscale("log")
    ax.set_xlabel("número de células $k$")
    ax.set_ylabel("EQM de teste")
    ax.yaxis.set_major_formatter(virgula)
    fig.tight_layout()
    salvar(fig, CAP, "previsao_ml")


# --------------------------------------------------------------------
def credibilidade():
    """Fator de credibilidade e prêmios atualizados ano a ano."""
    rng = np.random.default_rng(8)
    alfa, beta = 2.0, 10.0
    fig, axs = plt.subplots(1, 2, figsize=(6.4, 2.5))
    ax = axs[0]
    n = np.arange(0, 41)
    for k, b in enumerate([5, 10, 20]):
        ax.plot(n, n / (n + b), color=CATEG[k], label=f"$\\beta={b}$")
    ax.set_xlabel("anos de histórico $n$")
    ax.set_ylabel("credibilidade $Z_n$")
    ax.legend(fontsize=7)
    ax.yaxis.set_major_formatter(virgula)
    ax = axs[1]
    anos = 15
    for k, th in enumerate([0.08, 0.2, 0.45]):
        N = rng.poisson(th, anos)
        S = np.concatenate([[0], np.cumsum(N)])
        prem = 10 * (alfa + S) / (beta + np.arange(anos + 1))
        ax.step(np.arange(anos + 1), prem, where="post",
                color=CATEG[k],
                label=f"$\\theta={th:g}$".replace(".", "{,}"))
        ax.axhline(10 * th, color=CATEG[k], ls=":", lw=0.9)
    ax.set_xlabel("ano")
    ax.set_ylabel("prêmio puro (R$ mil)")
    ax.legend(fontsize=6.5, loc="upper right")
    ax.yaxis.set_major_formatter(virgula)
    fig.tight_layout()
    salvar(fig, CAP, "credibilidade")


# --------------------------------------------------------------------
def dois_envelopes():
    """E[outro|x]/x e ganho esperado de trocar abaixo de um limiar."""
    lam = 1 / 100
    x = np.linspace(1, 700, 400)
    e1, e2 = np.exp(-lam * x), np.exp(-lam * x / 2)
    p = e1 / (e1 + 0.5 * e2)
    razao = 2 * p + (1 - p) / 2
    fig, axs = plt.subplots(1, 2, figsize=(6.4, 2.5))
    ax = axs[0]
    ax.plot(x, razao, color=COR["primaria"],
            label=r"$E[\mathrm{outro}\,|\,x]/x$")
    ax.axhline(1.25, color=COR["destaque"], ls="--", lw=1,
               label="argumento ingênuo")
    ax.axhline(1, color=COR["cinza"], lw=0.8)
    lim = 400 * np.log(2)
    ax.axvline(lim, color=COR["cinza"], ls=":", lw=1)
    ax.text(lim + 10, 1.38, "limiar\n$4\\ln 2/\\lambda$", fontsize=7)
    ax.set_xlabel("quantia observada $x$")
    ax.legend(fontsize=6.5, loc="lower left")
    ax.yaxis.set_major_formatter(virgula)
    ax = axs[1]
    t = np.linspace(0, 1000, 300)

    def parcial(c):
        return 100 * (1 - np.exp(-c / 100) * (1 + c / 100))
    ganho = 150 + 0.5 * parcial(t) - 0.5 * parcial(t / 2)
    ax.plot(t, ganho, color=COR["primaria"])
    ax.axhline(150, color=COR["cinza"], ls="--", lw=1)
    ax.text(700, 151.5, "nunca ou sempre trocar", fontsize=7,
            ha="center")
    ax.axvline(lim, color=COR["cinza"], ls=":", lw=1)
    ax.set_xlabel("limiar $t$ (trocar se $x<t$)")
    ax.set_ylabel("ganho esperado")
    fig.tight_layout()
    salvar(fig, CAP, "dois_envelopes")


# --------------------------------------------------------------------
def incerteza():
    """Incerteza epistêmica e aleatória em função de n."""
    n = np.logspace(0, 3.3, 100)
    s2 = 1 / (1 / 100 + 3 * n)      # E[x^2] = 3 para x ~ U(0, 3)
    ep = 4 * s2
    fig, ax = plt.subplots(figsize=(6.2, 2.3))
    ax.fill_between(n, 0, np.ones_like(n), color=CATEG[0], alpha=0.5,
                    lw=0,
                    label=r"aleatória $E[\mathrm{Var}(Y|\theta)]$")
    ax.fill_between(n, 1, 1 + ep, color=CATEG[1], alpha=0.6, lw=0,
                    label=r"epistêmica $\mathrm{Var}(E[Y|\theta])$")
    ax.set_xscale("log")
    ax.set_xlabel("tamanho da amostra $n$")
    ax.set_ylabel("variância preditiva")
    ax.set_ylim(0, 2.6)
    ax.legend(fontsize=7, loc="upper right")
    ax.yaxis.set_major_formatter(virgula)
    salvar(fig, CAP, "incerteza")


if __name__ == "__main__":
    particoes()
    regressao_normal()
    min_max()
    variancia_total()
    borel_kolmogorov()
    martingais()
    previsao_sequencial()
    previsao_ml()
    credibilidade()
    dois_envelopes()
    incerteza()
