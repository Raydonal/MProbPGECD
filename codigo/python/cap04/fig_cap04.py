"""Cap. 4: Figuras do capítulo (variáveis aleatórias e fdas)."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import math  # noqa: E402
import numpy as np  # noqa: E402
import matplotlib.pyplot as plt  # noqa: E402
from matplotlib import ticker  # noqa: E402
from scipy import stats  # noqa: E402
from comum.estilo_livro import (  # noqa: E402
    COR, CATEG, aplicar_estilo, salvar)
from comum.gerador import Gerador  # noqa: E402

aplicar_estilo()
CAP = "cap04"
FMT = ticker.FuncFormatter(lambda v, p: f"{v:g}".replace(".", ","))


def virgula(*axs):
    for ax in axs:
        ax.xaxis.set_major_formatter(FMT)
        ax.yaxis.set_major_formatter(FMT)


def degraus(ax, xs, Fs, x0, x1, cor):
    """Desenha uma fda em escada com bolinhas cheias/vazias."""
    pts = [x0] + list(xs) + [x1]
    vals = [0] + list(Fs)
    for i in range(len(pts) - 1):
        ax.plot([pts[i], pts[i + 1]], [vals[i], vals[i]], color=cor)
    for x, a, b in zip(xs, [0] + list(Fs[:-1]), Fs):
        ax.plot(x, b, "o", color=cor, ms=4)
        ax.plot(x, a, "o", mfc="white", mec=cor, ms=4)
        ax.plot([x, x], [a, b], ":", color=cor, lw=0.8)


def cantor_F(x, n=40):
    """fda de Cantor por expansão ternária (n dígitos)."""
    x = np.clip(np.asarray(x, float), 0, 1)
    out = np.zeros_like(x)
    for j, xi in enumerate(x):
        if xi >= 1:
            out[j] = 1
            continue
        s, peso, y = 0.0, 0.5, xi
        for _ in range(n):
            y *= 3
            d = int(y)
            y -= d
            if d == 1:
                s += peso
                break
            s += peso * (d // 2)
            peso /= 2
        out[j] = s
    return out


# ------------------------------------------------------------------
def fig_fdas_tipos():
    fig, axs = plt.subplots(1, 4, figsize=(6.4, 1.9))
    # discreta: número de caras em 3 lances
    p = np.array([1, 3, 3, 1]) / 8
    degraus(axs[0], [0, 1, 2, 3], np.cumsum(p), -1, 4, CATEG[0])
    axs[0].set_title("discreta", fontsize=8)
    # contínua: exponencial
    x = np.linspace(-0.5, 4, 300)
    axs[1].plot(x, np.where(x < 0, 0, 1 - np.exp(-x)), color=CATEG[1])
    axs[1].set_title("absolutamente contínua", fontsize=8)
    # mista: espera no semáforo
    x1 = np.linspace(0, 2, 100)
    axs[2].plot([-0.7, 0], [0, 0], color=CATEG[2])
    axs[2].plot(x1, 0.4 + 0.3 * x1, color=CATEG[2])
    axs[2].plot([2, 2.7], [1, 1], color=CATEG[2])
    axs[2].plot(0, 0.4, "o", color=CATEG[2], ms=4)
    axs[2].plot(0, 0, "o", mfc="white", mec=CATEG[2], ms=4)
    axs[2].plot([0, 0], [0, 0.4], ":", color=CATEG[2], lw=0.8)
    axs[2].set_title("mista", fontsize=8)
    # singular: Cantor
    x = np.linspace(-0.1, 1.1, 1500)
    axs[3].plot(x, cantor_F(x), color=CATEG[4], lw=1.2)
    axs[3].set_title("singular (Cantor)", fontsize=8)
    for ax in axs:
        ax.set_ylim(-0.05, 1.08)
        ax.set_yticks([0, 0.5, 1])
        ax.tick_params(labelsize=7)
    virgula(*axs)
    fig.tight_layout(w_pad=0.6)
    salvar(fig, CAP, "fdas_tipos")


def fig_cantor_construcao():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.4),
                            gridspec_kw={"width_ratios": [1, 1.2]})
    ax = axs[0]
    ints = [(0.0, 1.0)]
    for nivel in range(6):
        for a, b in ints:
            ax.plot([a, b], [-nivel, -nivel], color=CATEG[0],
                    lw=4, solid_capstyle="butt")
        novo = []
        for a, b in ints:
            h = (b - a) / 3
            novo += [(a, a + h), (b - h, b)]
        ints = novo
    ax.set_yticks(range(0, -6, -1))
    ax.set_yticklabels([f"$C_{k}$" for k in range(6)])
    ax.set_ylim(-5.6, 0.6)
    ax.grid(False)
    ax.xaxis.set_major_formatter(FMT)
    ax.set_title("conjunto de Cantor: tira-se o terço do meio",
                 fontsize=8)
    ax = axs[1]
    x = np.linspace(0, 1, 2000)
    for k, cor in zip([1, 2, 3], [CATEG[1], CATEG[2], CATEG[3]]):
        # F_k: fda da uniforme sobre C_k (linear nos intervalos
        # de C_k)
        ints = [(0.0, 1.0)]
        for _ in range(k):
            ints = [p for a, b in ints
                    for p in ((a, a + (b - a) / 3),
                              (b - (b - a) / 3, b))]
        comp = sum(np.clip(x - a, 0, b - a) for a, b in ints)
        ax.plot(x, comp / (2 / 3) ** k, color=cor, lw=1, alpha=0.85,
                label=f"$F_{k}$")
    ax.plot(x, cantor_F(x), color=COR["primaria"], lw=1.4,
            label="$F$ (limite)")
    ax.legend(fontsize=7, loc="upper left")
    ax.set_title("escada do diabo: $F_n \\to F$ uniformemente",
                 fontsize=8)
    virgula(ax)
    fig.tight_layout()
    salvar(fig, CAP, "cantor_construcao")


def fig_quantil():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.5))
    ax = axs[0]
    c = CATEG[0]
    ax.plot([-0.5, 0], [0, 0], color=c)
    ax.plot([0, 1], [0, 0.5], color=c)
    ax.plot([1, 2], [0.75, 0.75], color=c)
    ax.plot([2, 3], [0.75, 1], color=c)
    ax.plot([3, 3.5], [1, 1], color=c)
    ax.plot(1, 0.75, "o", color=c, ms=4)
    ax.plot(1, 0.5, "o", mfc="white", mec=c, ms=4)
    ax.plot([1, 1], [0.5, 0.75], ":", color=c, lw=0.8)
    ax.annotate("salto: átomo\n$P(X=1)=1/4$", (1, 0.62), (1.5, 0.3),
                fontsize=7, arrowprops=dict(arrowstyle="->", lw=0.6))
    ax.annotate("patamar: $P(1<X<2)=0$", (1.5, 0.75), (0.2, 0.92),
                fontsize=7, arrowprops=dict(arrowstyle="->", lw=0.6))
    ax.set_title("fda $F$", fontsize=9)
    ax.set_xlabel("$x$")
    ax = axs[1]
    c = CATEG[1]
    ax.plot([0, 0.5], [0, 1], color=c)
    ax.plot([0.5, 0.75], [1, 1], color=c)
    ax.plot([0.75, 1], [2, 3], color=c)
    ax.plot(0.75, 1, "o", color=c, ms=4)
    ax.plot(0.75, 2, "o", mfc="white", mec=c, ms=4)
    ax.plot([0.75, 0.75], [1, 2], ":", color=c, lw=0.8)
    ax.annotate("patamar de $F^{-1}$\n(vem do salto)", (0.62, 1),
                (0.05, 1.7), fontsize=7,
                arrowprops=dict(arrowstyle="->", lw=0.6))
    ax.annotate("salto de $F^{-1}$\n(vem do patamar)", (0.75, 1.5),
                (0.8, 0.5), fontsize=7,
                arrowprops=dict(arrowstyle="->", lw=0.6))
    ax.set_title("função quantil "
                 "$F^{-1}(u)=\\inf\\{x: F(x)\\geq u\\}$",
                 fontsize=9)
    ax.set_xlabel("$u$")
    virgula(*axs)
    fig.tight_layout()
    salvar(fig, CAP, "quantil")


def fig_inversao_weibull():
    k, eta = 1.5, 10.0
    g = Gerador(2027)
    u = g.unif(5)
    t = eta * (-np.log(u)) ** (1 / k)       # fórmula do exemplo 01
    uF = 1 - u                              # F(t) = 1 - u
    fig, ax = plt.subplots(figsize=(6.2, 2.6))
    x = np.linspace(0, 25, 400)
    ax.plot(x, 1 - np.exp(-(x / eta) ** k), color=COR["primaria"])
    for ui, ti in zip(uF, t):
        ax.annotate("", (ti, ui), (0, ui),
                    arrowprops=dict(arrowstyle="->", color=CATEG[1],
                                    lw=0.8))
        ax.annotate("", (ti, 0), (ti, ui),
                    arrowprops=dict(arrowstyle="->", color=CATEG[2],
                                    lw=0.8))
        ax.plot(ti, 0, "o", color=CATEG[2], ms=4, clip_on=False)
    ax.text(0.4, 0.985, "$1-U_i$", fontsize=7, color=CATEG[1],
            va="top")
    ax.text(15.5, 0.06, "tempos simulados $T_i=F^{-1}(1-U_i)$",
            fontsize=7, color=CATEG[2])
    ax.text(18, 0.83, "$F(t)=1-e^{-(t/10)^{1,5}}$", fontsize=8)
    ax.set_xlim(0, 25)
    ax.set_ylim(0, 1.02)
    ax.set_xlabel("tempo até a falha (anos)")
    ax.set_ylabel("$F(t)$")
    virgula(ax)
    salvar(fig, CAP, "inversao_weibull")


def fig_transformada_integral():
    rng = np.random.default_rng(4)
    n = 20000
    x = np.abs(rng.standard_normal(n))
    v = 2 * stats.norm.cdf(x) - 1
    fig, axs = plt.subplots(1, 3, figsize=(6.4, 2.2))
    axs[0].hist(x, bins=40, density=True, color=CATEG[0], ec="white",
                lw=0.3)
    axs[0].set_title("$X=|Z|$", fontsize=9)
    axs[1].hist(v, bins=20, density=True, color=CATEG[2], ec="white",
                lw=0.3)
    axs[1].axhline(1, color=COR["cinza"], ls="--", lw=0.8)
    axs[1].set_title("$F(X)$: uniforme", fontsize=9)
    axs[1].set_ylim(0, 1.6)
    d = rng.binomial(3, 1 / 6, n)
    F = np.cumsum([125, 75, 15, 1]) / 216
    vals, cont = np.unique(F[d], return_counts=True)
    axs[2].bar(vals, cont / n, width=0.025, color=CATEG[1])
    axs[2].set_title("$F(X)$, $X$ discreta: não é", fontsize=9)
    axs[2].set_xlim(0, 1.05)
    axs[2].set_ylabel("probabilidade", fontsize=7)
    for ax in axs:
        ax.tick_params(labelsize=7)
    virgula(*axs)
    fig.tight_layout(w_pad=0.8)
    salvar(fig, CAP, "transformada_integral")


def fig_aceitacao_rejeicao():
    rng = np.random.default_rng(7)
    c = math.sqrt(2 * math.e / math.pi)
    m = 1500
    y = rng.laplace(size=m)
    u = rng.uniform(size=m)
    altura = u * c * 0.5 * np.exp(-np.abs(y))
    f = stats.norm.pdf(y)
    ac = altura <= f
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.5),
                            gridspec_kw={"width_ratios": [1.5, 1]})
    ax = axs[0]
    xs = np.linspace(-4, 4, 400)
    ax.scatter(y[ac], altura[ac], s=3, color=CATEG[2], label="aceito")
    ax.scatter(y[~ac], altura[~ac], s=3, color=CATEG[1],
               label="rejeitado")
    ax.plot(xs, c * 0.5 * np.exp(-np.abs(xs)), color=COR["cinza"],
            label="$c\\,g$ (envelope)")
    ax.plot(xs, stats.norm.pdf(xs), color=COR["primaria"],
            label="$f$ (alvo)")
    ax.set_xlim(-4, 4)
    ax.legend(fontsize=7, loc="upper right", markerscale=2)
    ax.set_title("pontos uniformes sob $c\\,g$", fontsize=9)
    ax = axs[1]
    ax.hist(y[ac], bins=25, density=True, color=CATEG[2], ec="white",
            lw=0.3)
    ax.plot(xs, stats.norm.pdf(xs), color=COR["primaria"])
    ax.set_title(f"aceitos ({ac.mean():.0%})".replace(".", ","),
                 fontsize=9)
    virgula(*axs)
    fig.tight_layout()
    salvar(fig, CAP, "aceitacao_rejeicao")


def fig_densidade_histogramas():
    rng = np.random.default_rng(11)

    def amostra(n):
        z = rng.uniform(size=n) < 0.35
        return np.where(z, rng.normal(1, 0.5, n),
                        rng.gamma(4, 1, n) + 1.5)

    def dens(x):
        return (0.35 * stats.norm.pdf(x, 1, 0.5)
                + 0.65 * stats.gamma.pdf(x - 1.5, 4))

    fig, axs = plt.subplots(1, 3, figsize=(6.4, 2.1), sharey=True)
    xs = np.linspace(-1, 14, 400)
    for ax, n, h in zip(axs, [100, 2000, 200000], [1.0, 0.4, 0.08]):
        ax.hist(amostra(n), bins=np.arange(-1, 14 + h, h),
                density=True,
                color=CATEG[0], ec="white", lw=0.2 if h > 0.1 else 0)
        ax.plot(xs, dens(xs), color=CATEG[1], lw=1.2)
        ax.set_title(f"$n={n}$, largura $h={h:g}$"
                     .replace(".", "{,}"),
                     fontsize=8)
        ax.tick_params(labelsize=7)
        ax.set_xlim(-1, 14)
    virgula(*axs)
    fig.tight_layout(w_pad=0.5)
    salvar(fig, CAP, "densidade_histogramas")


def fig_densidade_maior1():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.2))
    ax = axs[0]
    ax.fill_between([0, 0.25], [4, 4], color=CATEG[0], alpha=0.35)
    ax.plot([-0.2, 0, 0, 0.25, 0.25, 1], [0, 0, 4, 4, 0, 0],
            color=CATEG[0])
    ax.text(0.3, 3.3, "$f=4$ em $[0;1/4]$\nárea $=4\\times 1/4=1$",
            fontsize=7)
    ax.set_title("$\\mathrm{U}(0,1/4)$", fontsize=9)
    ax = axs[1]
    x = np.linspace(0.002, 0.998, 500)
    ax.fill_between(x, stats.beta.pdf(x, 0.5, 0.5), color=CATEG[2],
                    alpha=0.35)
    ax.plot(x, stats.beta.pdf(x, 0.5, 0.5), color=CATEG[2])
    ax.set_ylim(0, 6)
    ax.text(0.27, 4.2, "$f(x)\\to\\infty$ nas bordas,\nmas área $=1$",
            fontsize=7)
    ax.set_title("$\\mathrm{Beta}(1/2,1/2)$ (arco-seno)", fontsize=9)
    virgula(*axs)
    fig.tight_layout()
    salvar(fig, CAP, "densidade_maior1")


def fig_mudanca_variavel():
    rng = np.random.default_rng(3)
    z = rng.standard_normal(50000)
    fig, axs = plt.subplots(1, 3, figsize=(6.4, 2.2))
    ax = axs[0]
    x = np.linspace(-2.2, 2.2, 400)
    ax.plot(x, np.exp(x), color=COR["primaria"])
    for a in np.linspace(-2, 2, 9):
        ax.plot([a, a], [0, np.exp(a)], color=CATEG[0], lw=0.5)
        ax.plot([-2.2, a], [np.exp(a), np.exp(a)], color=CATEG[1],
                lw=0.5)
    ax.set_xlim(-2.2, 2.2)
    ax.set_ylim(0, 9.2)
    ax.set_title("$y=e^x$: malha igual em $x$\nfica esticada em $y$",
                 fontsize=8)
    ax = axs[1]
    yv = np.exp(z)
    ax.hist(yv[yv < 8], bins=80, density=True, color=CATEG[0],
            ec="white", lw=0)
    ys = np.linspace(0.01, 8, 400)
    ax.plot(ys, stats.norm.pdf(np.log(ys)) / ys, color=CATEG[1])
    ax.set_title("$Y=e^Z$: $f_Y(y)=\\phi(\\log y)/y$", fontsize=8)
    ax = axs[2]
    w = z ** 2
    ax.hist(w[w < 5], bins=80, density=True, color=CATEG[0],
            ec="white", lw=0)
    ws = np.linspace(0.02, 5, 400)
    ax.plot(ws, stats.chi2.pdf(ws, 1), color=CATEG[1])
    ax.set_ylim(0, 2)
    ax.set_title("$W=Z^2$: dois ramos somados", fontsize=8)
    for a in axs:
        a.tick_params(labelsize=7)
    virgula(*axs)
    fig.tight_layout(w_pad=0.5)
    salvar(fig, CAP, "mudanca_variavel")


def fig_risco():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.4))
    t = np.linspace(0.01, 3, 400)
    for kk, cor in zip([0.5, 1, 1.5, 3], CATEG):
        h = kk * t ** (kk - 1)
        axs[0].plot(t, h, color=cor)
        axs[1].plot(t, np.exp(-t ** kk), color=cor,
                    label=f"$k={kk:g}$".replace(".", "{,}"))
    hb = 0.5 * t ** -0.5 / 2 + 0.3 + 3 * (t / 3) ** 6 * 2
    axs[0].plot(t, hb, color=COR["cinza"], ls="--", lw=1)
    axs[0].text(2.05, 3.3, "banheira", fontsize=7, color=COR["cinza"],
                ha="right")
    axs[0].set_ylim(0, 4)
    axs[0].set_title("função de risco $h(t)$", fontsize=9)
    axs[1].set_title("sobrevivência $S(t)=e^{-t^k}$", fontsize=9)
    axs[1].legend(fontsize=7)
    for a in axs:
        a.set_xlabel("$t$")
    virgula(*axs)
    fig.tight_layout()
    salvar(fig, CAP, "risco")


def fig_caudas():
    fig, ax = plt.subplots(figsize=(6.2, 2.6))
    x = np.logspace(0, 2, 300)
    cur = [("normal $N(0,1)$", stats.norm.sf(x)),
           ("exponencial", np.exp(-x)),
           ("$t_3$", 2 * stats.t.sf(x, 3) / 2),
           ("Pareto $\\alpha=1{,}5$", x ** -1.5)]
    for (nome, s), cor in zip(cur, CATEG):
        m = s > 1e-12
        ax.loglog(x[m], s[m], color=cor)
        i = np.where(m)[0][-1]
        ax.text(x[i] * 1.05, s[i], nome, fontsize=7, color="#222222",
                va="center")
    ax.set_ylim(1e-12, 1.5)
    ax.set_xlim(1, 400)
    ax.set_xlabel("$x$ (escala log)")
    ax.set_ylabel("$P(X>x)$ (escala log)")
    ax.set_title("caudas: retas em escala log-log indicam "
                 "lei de potência",
                 fontsize=9)
    salvar(fig, CAP, "caudas")


def fig_extremos():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.4))
    x = np.linspace(-3, 6, 500)
    for n, cor in zip([1, 2, 5, 50], CATEG):
        # densidade de M_n - log n, com M_n = max de n Exp(1)
        y = x + math.log(n)
        f = np.where(y > 0,
                     n * np.exp(-y) * (1 - np.exp(-y)) ** (n - 1), 0)
        axs[0].plot(x, f, color=cor, lw=1.1, label=f"$n={n}$")
    axs[0].plot(x, np.exp(-x - np.exp(-x)), color="black", ls="--",
                lw=1, label="Gumbel")
    axs[0].legend(fontsize=7)
    axs[0].set_title("densidade de $M_n-\\log n$ (exponenciais)",
                     fontsize=8)
    ax = axs[1]
    rng = np.random.default_rng(5)
    dados = rng.exponential(size=(5, 365))
    ax.plot(np.arange(365 * 5), dados.ravel(), color=CATEG[0], lw=0.4)
    for i in range(5):
        j = dados[i].argmax()
        ax.plot(365 * i + j, dados[i, j], "o", color=CATEG[1], ms=4)
        ax.axvline(365 * i, color=COR["cinza"], lw=0.5)
    ax.set_title("máximos anuais (blocos de 365 dias)", fontsize=8)
    ax.set_xlabel("dia")
    virgula(*axs)
    fig.tight_layout()
    salvar(fig, CAP, "extremos")


def fig_seguro():
    mu, s, d, L = 8.0, 1.0, 1000.0, 15000.0
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.4))
    x = np.linspace(1, 20000, 600)
    axs[0].plot(x, stats.lognorm.cdf(x, s, scale=math.exp(mu)),
                color=CATEG[0], label="perda $X$")
    yv = np.linspace(0, L, 600)
    Fy = stats.lognorm.cdf(yv + d, s, scale=math.exp(mu))
    c = CATEG[1]
    axs[0].plot(yv, Fy, color=c, label="indenização $Y$")
    axs[0].plot([L, 20000], [1, 1], color=c)
    axs[0].plot([0, 0], [0, Fy[0]], ":", color=c, lw=0.8)
    axs[0].plot(0, Fy[0], "o", color=c, ms=4)
    axs[0].plot(L, 1, "o", color=c, ms=4)
    axs[0].plot(L, Fy[-1], "o", mfc="white", mec=c, ms=4)
    axs[0].plot([L, L], [Fy[-1], 1], ":", color=c, lw=0.8)
    axs[0].legend(fontsize=7, loc="lower right")
    axs[0].set_title("fdas (R\\$)", fontsize=9)
    axs[0].xaxis.set_major_formatter(ticker.FuncFormatter(
        lambda v, p: f"{v / 1000:g} mil"))
    axs[0].tick_params(labelsize=7)
    axs[0].yaxis.set_major_formatter(FMT)
    ax = axs[1]
    p0 = stats.norm.cdf((math.log(d) - mu) / s)
    pL = stats.norm.sf((math.log(d + L) - mu) / s)
    ax.bar([0, 1, 2], [p0, 1 - p0 - pL, pL],
           color=[CATEG[1], CATEG[0], CATEG[1]])
    ax.set_xticks([0, 1, 2],
                  ["$Y=0$\n(átomo)", "$0<Y<L$\n(parte contínua)",
                   "$Y=L$\n(átomo)"], fontsize=7)
    for i, p in enumerate([p0, 1 - p0 - pL, pL]):
        ax.text(i, p + 0.02, f"{p:.3f}".replace(".", ","),
                ha="center", fontsize=7)
    ax.set_ylim(0, 1)
    ax.set_title("onde está a massa de $Y$", fontsize=9)
    ax.yaxis.set_major_formatter(FMT)
    fig.tight_layout()
    salvar(fig, CAP, "seguro")


def fig_var():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.4))
    nu = 4
    esc = math.sqrt((nu - 2) / nu)
    x = np.linspace(-5, 5, 600)
    ft = stats.t.pdf(x / esc, nu) / esc
    axs[0].plot(x, stats.norm.pdf(x), color=CATEG[0], label="normal")
    axs[0].plot(x, ft, color=CATEG[1],
                label="$t_4$ (mesma variância)")
    qn = stats.norm.ppf(0.99)
    qt = stats.t.ppf(0.99, nu) * esc
    m = x >= qt
    axs[0].fill_between(x[m], ft[m], color=CATEG[1], alpha=0.4)
    axs[0].axvline(qn, color=CATEG[0], lw=0.8, ls="--")
    axs[0].axvline(qt, color=CATEG[1], lw=0.8, ls="--")
    axs[0].text(qt + 0.1, 0.25, "VaR$_{99\\%}$", fontsize=7)
    axs[0].set_xlabel("perda (em desvios-padrão)")
    axs[0].legend(fontsize=7, loc="upper left")
    axs[0].set_title("densidades das perdas", fontsize=9)
    ax = axs[1]
    u = np.linspace(0.95, 0.9995, 300)
    ax.plot(u, stats.norm.ppf(u), color=CATEG[0], label="normal")
    ax.plot(u, stats.t.ppf(u, nu) * esc, color=CATEG[1],
            label="$t_4$")
    ax.axvline(0.99, color=COR["cinza"], lw=0.6)
    ax.set_xlabel("nível $u$")
    ax.set_title("função quantil (VaR$_u$)", fontsize=9)
    ax.legend(fontsize=7)
    virgula(*axs)
    fig.tight_layout()
    salvar(fig, CAP, "var_quantil")


def fig_cheias():
    media, dias, anos = 8.0, 365, 60
    g = Gerador(2027)                       # série do exemplo 08
    M = (-media * np.log(g.unif(dias * anos))).reshape(anos, dias)
    M = M.max(axis=1)
    beta = M.std(ddof=1) * math.sqrt(6) / math.pi
    mu = M.mean() - 0.5772156649 * beta
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.5))
    axs[0].bar(np.arange(1, anos + 1), M, color=CATEG[0], width=0.8)
    axs[0].axhline(84.0, color=CATEG[1], lw=1)
    axs[0].text(14, 95, "nível de 100 anos (84 mm)", fontsize=7)
    axs[0].set_ylim(0, 104)
    axs[0].set_xlabel("ano")
    axs[0].set_ylabel("máximo anual (mm)")
    ax = axs[1]
    Ms = np.sort(M)
    p = np.arange(1, anos + 1) / (anos + 1)
    Tr = 1 / (1 - p)
    ax.semilogx(Tr, Ms, "o", color=CATEG[0], ms=3, label="observado")
    Tg = np.logspace(0.01, 3, 200)
    ax.semilogx(Tg, mu - beta * np.log(-np.log(1 - 1 / Tg)),
                color=CATEG[1], label="Gumbel ajustada")
    ax.semilogx(Tg,
                media * (math.log(dias)
                         - np.log(-np.log(1 - 1 / Tg))),
                color=COR["cinza"], ls="--", lw=1,
                label="modelo verdadeiro")
    ax.set_xlabel("período de retorno $T$ (anos)")
    ax.set_ylabel("nível (mm)")
    ax.legend(fontsize=7)
    ax.xaxis.set_major_formatter(FMT)
    fig.tight_layout()
    salvar(fig, CAP, "cheias")


def fig_calibracao_pit():
    """Histogramas PIT: modelo correto, superconfiante e
    recalibrado."""
    n_cal = n_tes = 2000
    g = Gerador(2027)
    x = g.unif(n_cal + n_tes)
    z = g.normal(n_cal + n_tes)
    mu, s = 2 * x, 0.5 + x
    y = mu + s * z
    vA = stats.norm.cdf((y - mu) / s)[n_cal:]
    vB = stats.norm.cdf((y - mu) / 0.5)
    cal = np.sort(vB[:n_cal])
    vR = np.searchsorted(cal, vB[n_cal:], side="right") / n_cal
    fig, axs = plt.subplots(1, 3, figsize=(6.4, 2.0), sharey=True)
    titulos = ["modelo A (correto)", "modelo B (superconfiante)",
               "B recalibrado"]
    for ax, v, t, c in zip(axs, [vA, vB[n_cal:], vR], titulos,
                           [CATEG[2], CATEG[1], CATEG[0]]):
        ax.hist(v, bins=10, range=(0, 1), density=True, color=c,
                ec="white", lw=0.4)
        ax.axhline(1, color=COR["cinza"], ls="--", lw=0.8)
        ax.set_title(t, fontsize=8)
        ax.set_xlabel("PIT", fontsize=7)
        ax.tick_params(labelsize=7)
    axs[0].set_ylabel("densidade", fontsize=7)
    virgula(*axs)
    fig.tight_layout(w_pad=0.6)
    salvar(fig, CAP, "calibracao_pit")


if __name__ == "__main__":
    fig_fdas_tipos()
    fig_cantor_construcao()
    fig_quantil()
    fig_inversao_weibull()
    fig_transformada_integral()
    fig_aceitacao_rejeicao()
    fig_densidade_histogramas()
    fig_densidade_maior1()
    fig_mudanca_variavel()
    fig_risco()
    fig_caudas()
    fig_extremos()
    fig_seguro()
    fig_var()
    fig_cheias()
    fig_calibracao_pit()
