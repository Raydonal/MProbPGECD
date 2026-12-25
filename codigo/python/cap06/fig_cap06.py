"""Figuras do Capítulo 6: vetores aleatórios e transformações."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
import matplotlib.pyplot as plt  # noqa: E402
from matplotlib import ticker  # noqa: E402
from matplotlib.patches import (  # noqa: E402
    Polygon, Circle, Rectangle)
from scipy.stats import norm, beta, multivariate_normal  # noqa: E402
from math import comb, factorial  # noqa: E402
from comum.estilo_livro import (  # noqa: E402
    COR, CATEG, aplicar_estilo, salvar)

aplicar_estilo()
FMT = ticker.FuncFormatter(lambda v, p: f"{v:g}".replace(".", ","))


def virgula(ax, eixos="xy"):
    if "x" in eixos:
        ax.xaxis.set_major_formatter(FMT)
    if "y" in eixos:
        ax.yaxis.set_major_formatter(FMT)


# ------------------------------------------------------------------
def conjunta_marginais():
    """f(x,y) = e^{-y} em 0 < x < y; marginais Exp(1) e Gama(2,1)."""
    fig = plt.figure(figsize=(4.8, 3.9))
    gs = fig.add_gridspec(2, 2, width_ratios=[4, 1.2],
                          height_ratios=[1.2,
                                         4], wspace=0.06, hspace=0.06)
    ax = fig.add_subplot(gs[1, 0])
    axx = fig.add_subplot(gs[0, 0], sharex=ax)
    axy = fig.add_subplot(gs[1, 1], sharey=ax)
    x = np.linspace(0, 4, 400)
    y = np.linspace(0, 6, 600)
    X, Y = np.meshgrid(x, y)
    F = np.where(X < Y, np.exp(-Y), np.nan)
    niv = np.exp(-np.arange(6.5, -0.5, -0.5))
    ax.contourf(X, Y, F, levels=np.concatenate([[0], niv]),
                cmap="Blues")
    ax.contour(X, Y, F, levels=niv[:-1], colors="white",
               linewidths=0.4)
    ax.text(0.15, 5.4, r"$f(x,y)=e^{-y}$, $0<x<y$", fontsize=8,
            color=COR["primaria"])
    rng = np.random.default_rng(6)
    e = rng.exponential(size=(250, 2))
    ax.scatter(e[:, 0], e[:, 0] + e[:, 1], s=3, color=COR["destaque"],
               alpha=0.7, lw=0)
    ax.plot([0, 4], [0, 4], color=COR["cinza"], lw=0.8, ls="--")
    ax.text(2.6, 1.3, "$y = x$\n(fronteira\ndo suporte)", fontsize=7,
            color=COR["cinza"])
    ax.set_xlim(0, 4)
    ax.set_ylim(0, 6)
    ax.set_xlabel("$x$")
    ax.set_ylabel("$y$")
    axx.plot(x, np.exp(-x), color=COR["primaria"])
    axx.fill_between(x, np.exp(-x), color=COR["primaria"], alpha=0.15)
    axx.text(1.5, 0.55, r"$f_X(x)=e^{-x}$", fontsize=8)
    axy.plot(y * np.exp(-y), y, color=COR["secundaria"])
    axy.fill_betweenx(y, y * np.exp(-y), color=COR["secundaria"],
                      alpha=0.15)
    axy.text(0.05, 5.2, "$f_Y(y)$\n$=ye^{-y}$", fontsize=8)
    plt.setp(axx.get_xticklabels(), visible=False)
    plt.setp(axy.get_yticklabels(), visible=False)
    axx.set_yticks([])
    axy.set_xticks([])
    for a in (axx, axy):
        a.grid(False)
    salvar(fig, "cap06", "conjunta_marginais")


# ------------------------------------------------------------------
def normal_bivariada():
    rhos = [-0.7, 0.0, 0.5, 0.9]
    fig, axs = plt.subplots(1, 4, figsize=(6.4, 1.95), sharey=True)
    rng = np.random.default_rng(2)
    g = np.linspace(-3.2, 3.2, 200)
    X, Y = np.meshgrid(g, g)
    for ax, r in zip(axs, rhos):
        S = np.array([[1, r], [r, 1]])
        z = rng.multivariate_normal([0, 0], S, size=400)
        ax.scatter(z[:, 0], z[:, 1], s=2, color=CATEG[0], alpha=0.45,
                   lw=0)
        F = multivariate_normal([0, 0], S).pdf(np.dstack([X, Y]))
        ax.contour(X, Y, F, levels=5, colors=COR["destaque"],
                   linewidths=0.8)
        ax.set_title(rf"$\rho = {r:g}$".replace(".", "{,}"),
                     fontsize=9)
        ax.set_xlim(-3.2, 3.2)
        ax.set_ylim(-3.2, 3.2)
        ax.set_aspect("equal")
        ax.set_xticks([-2, 0, 2])
        ax.set_yticks([-2, 0, 2])
        ax.set_xlabel("$x_1$")
    axs[0].set_ylabel("$x_2$")
    salvar(fig, "cap06", "normal_bivariada")


# ------------------------------------------------------------------
def normal_condicional():
    r = 0.7
    fig, ax = plt.subplots(figsize=(4.6, 3.3))
    g1 = np.linspace(-3, 3, 300)
    g2 = np.linspace(-3.2, 3.2, 300)
    X, Y = np.meshgrid(g1, g2)
    F = multivariate_normal([0, 0], [[1, r], [r,
        1]]).pdf(np.dstack([X, Y]))
    ax.contourf(X, Y, F, levels=8, cmap="Blues", alpha=0.85)
    ax.plot(g1, r * g1, color=COR["destaque"], lw=1.4)
    ax.text(1.9, 1.75, r"$y=\rho x$", color=COR["destaque"],
            fontsize=8,
            ha="right")
    s = np.sqrt(1 - r ** 2)
    for x0 in (-1.6, 0.0, 1.6):
        yy = np.linspace(r * x0 - 3 * s, r * x0 + 3 * s, 200)
        f = norm.pdf(yy, r * x0, s)
        ax.axvline(x0, color=COR["cinza"], lw=0.6, ls=":")
        ax.plot(x0 + 0.7 * f, yy, color=COR["primaria"], lw=1.4)
        ax.fill_betweenx(yy, x0, x0 + 0.7 * f, color=COR["ouro"],
                         alpha=0.35)
    ax.text(-2.9, 2.75,
            r"$Y\mid X=x\ \sim\ \mathrm{N}(\rho x,\,1-\rho^2)$",
            fontsize=8)
    ax.set_xlabel("$x$")
    ax.set_ylabel("$y$")
    ax.set_xlim(-3, 3)
    ax.set_ylim(-3.2, 3.2)
    salvar(fig, "cap06", "normal_condicional")


# ------------------------------------------------------------------
def correlacao_zero():
    rng = np.random.default_rng(3)
    fig, axs = plt.subplots(1, 3, figsize=(6.4, 2.2))
    x = rng.standard_normal(700)
    axs[0].scatter(x, x ** 2, s=3, color=CATEG[0], alpha=0.6, lw=0)
    axs[0].set_title(r"$(X, X^2)$: $\rho = 0$", fontsize=9)
    axs[0].set_xlabel("$X$")
    p = rng.uniform(-1, 1, size=(1500, 2))
    p = p[(p ** 2).sum(axis=1) < 1][:800]
    axs[1].scatter(p[:, 0], p[:, 1], s=3, color=CATEG[2], alpha=0.6,
                   lw=0)
    axs[1].add_patch(Rectangle((0.75, 0.75), 0.4, 0.4,
                               fc=COR["destaque"],
                               alpha=0.25, ec=COR["destaque"]))
    axs[1].text(0.95, 1.22, "prob. 0", ha="center", fontsize=7,
                color=COR["destaque"])
    axs[1].set_xlim(-1.2, 1.25)
    axs[1].set_ylim(-1.2, 1.4)
    axs[1].set_aspect("equal")
    axs[1].set_title("uniforme no disco", fontsize=9)
    s = np.where(rng.random(700) < 0.5, -1, 1)
    axs[2].scatter(x, s * x, s=3, color=CATEG[1], alpha=0.6, lw=0)
    axs[2].set_title(r"$(X, SX)$: marginais N(0,1)", fontsize=9)
    axs[2].set_xlabel("$X$")
    for a in axs:
        virgula(a)
    fig.tight_layout(w_pad=0.6)
    salvar(fig, "cap06", "correlacao_zero")


# ------------------------------------------------------------------
def jacobiano_grade():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.8),
                            gridspec_kw={"width_ratios": [1.25, 1]})
    nr, nt = 8, 8
    rr = np.linspace(0, 1, nr + 1)
    tt = np.linspace(0, np.pi / 2, nt + 1)
    cmap = plt.get_cmap("YlOrBr")
    for i in range(nr):
        for j in range(nt):
            cor = cmap(0.15 + 0.75 * (rr[i] + rr[i + 1]) / 2)
            axs[0].add_patch(Rectangle((rr[i], tt[j]),
                                       rr[i + 1] - rr[i],
                                       tt[j + 1] - tt[j], fc=cor,
                                       ec="white", lw=0.8))
            r = np.linspace(rr[i], rr[i + 1], 10)
            t = np.linspace(tt[j], tt[j + 1], 10)
            borda = np.concatenate([
                np.column_stack([r, np.full(10, tt[j])]),
                np.column_stack([np.full(10, rr[i + 1]), t]),
                np.column_stack([r[::-1], np.full(10, tt[j + 1])]),
                np.column_stack([np.full(10, rr[i]), t[::-1]])])
            xy = np.column_stack([borda[:, 0] * np.cos(borda[:, 1]),
                                  borda[:, 0] * np.sin(borda[:, 1])])
            axs[1].add_patch(Polygon(xy, fc=cor, ec="white", lw=0.8))
    # célula destacada e seu paralelogramo tangente
    i, j = 5, 2
    r0, t0 = rr[i], tt[j]
    dr, dt = rr[1], tt[1]
    axs[0].add_patch(Rectangle((r0, t0), dr, dt, fc="none",
                               ec=COR["primaria"], lw=1.6))
    axs[0].annotate(r"$\Delta r\,\Delta\theta$", (r0 + dr / 2,
                                                  t0 + dt / 2),
                    (0.25, 1.35), fontsize=8, color=COR["primaria"],
                    arrowprops=dict(arrowstyle="->",
                                    color=COR["primaria"]))
    p0 = np.array([r0 * np.cos(t0), r0 * np.sin(t0)])
    a = np.array([np.cos(t0), np.sin(t0)]) * dr
    b = np.array([-np.sin(t0), np.cos(t0)]) * r0 * dt
    axs[1].add_patch(Polygon([p0, p0 + a, p0 + a + b, p0 + b],
                             fc="none",
                             ec=COR["primaria"], lw=1.6))
    axs[1].annotate(r"$\approx r\,\Delta r\,\Delta\theta$",
                    tuple(p0 + (a + b) / 2), (0.05, 1.08), fontsize=8,
                    color=COR["primaria"],
                    arrowprops=dict(arrowstyle="->",
                                    color=COR["primaria"]))
    axs[0].set_xlim(-0.02, 1.02)
    axs[0].set_ylim(-0.03, 1.62)
    axs[0].set_xlabel("$r$")
    axs[0].set_ylabel(r"$\theta$")
    axs[0].set_yticks([0, np.pi / 4, np.pi / 2])
    axs[0].set_yticklabels(["0", r"$\pi/4$", r"$\pi/2$"])
    axs[0].set_title(r"domínio $(r,\theta)$: células de mesma área",
                     fontsize=8.5)
    axs[1].set_xlim(-0.02, 1.05)
    axs[1].set_ylim(-0.02, 1.2)
    axs[1].set_aspect("equal")
    axs[1].set_xlabel("$x = r\\cos\\theta$")
    axs[1].set_ylabel("$y = r\\sin\\theta$")
    axs[1].set_title(r"imagem: área multiplicada por $|J| = r$",
                     fontsize=8.5)
    for a_ in axs:
        a_.grid(False)
        virgula(a_, "x")
    virgula(axs[1], "y")
    fig.tight_layout(w_pad=1.2)
    salvar(fig, "cap06", "jacobiano_grade")


# ------------------------------------------------------------------
def box_muller():
    rng = np.random.default_rng(5)
    n = 1500
    u = rng.random((n, 2))
    r = np.sqrt(-2 * np.log(u[:, 0]))
    z = np.column_stack([r * np.cos(2 * np.pi * u[:, 1]),
                         r * np.sin(2 * np.pi * u[:, 1])])
    fora = u[:, 0] < np.exp(-2)
    cores = plt.get_cmap("viridis")(u[:, 1])
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.9))
    axs[0].axvspan(0, np.exp(-2), color=COR["destaque"], alpha=0.15)
    axs[0].scatter(u[:, 0], u[:, 1], s=3, c=cores, lw=0)
    axs[0].scatter(u[fora, 0], u[fora, 1], s=6, facecolor="none",
                   edgecolor=COR["destaque"], lw=0.6)
    axs[0].set_xlabel("$U_1$")
    axs[0].set_ylabel("$U_2$ (cor = ângulo)")
    axs[0].set_aspect("equal")
    axs[0].text(0.15, 1.04, r"$U_1<e^{-2}$", color=COR["destaque"],
                fontsize=8)
    axs[0].set_title("uniformes no quadrado", fontsize=9)
    axs[1].scatter(z[:, 0], z[:, 1], s=3, c=cores, lw=0)
    axs[1].scatter(z[fora, 0], z[fora, 1], s=6, facecolor="none",
                   edgecolor=COR["destaque"], lw=0.6)
    axs[1].add_patch(Circle((0, 0), 2, fc="none", ec=COR["destaque"],
                            lw=1.0, ls="--"))
    axs[1].text(1.5, 2.3, r"$Z_1^2+Z_2^2>4$", color=COR["destaque"],
                fontsize=8)
    axs[1].set_xlim(-3.8, 3.8)
    axs[1].set_ylim(-3.8, 3.8)
    axs[1].set_aspect("equal")
    axs[1].set_xlabel("$Z_1$")
    axs[1].set_ylabel("$Z_2$")
    axs[1].set_title("normais no plano", fontsize=9)
    virgula(axs[0])
    fig.tight_layout(w_pad=1.5)
    salvar(fig, "cap06", "box_muller")


# ------------------------------------------------------------------
def dens_ih(x, n):
    x = np.asarray(x, float)
    s = np.zeros_like(x)
    for k in range(n + 1):
        s += (-1) ** k * comb(n, k) * np.clip(x - k, 0,
                                              None) ** (n - 1)
    return np.where((x > 0) & (x < n), s / factorial(n - 1), 0.0)


def convolucao_uniformes():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.5))
    x = np.linspace(-0.2, 4.2, 900)
    for n, c in zip(range(1, 5), CATEG):
        if n == 1:
            y = np.where((x > 0) & (x < 1), 1.0, 0.0)
        else:
            y = dens_ih(x, n)
        axs[0].plot(x, y, color=c, label=f"$S_{n}$")
    axs[0].legend(fontsize=7.5)
    axs[0].set_xlabel("$s$")
    axs[0].set_title("densidade de $S_n=U_1+\\dots+U_n$", fontsize=9)
    z = np.linspace(-3.5, 3.5, 600)
    axs[1].plot(z, norm.pdf(z), color="black", lw=2.2, alpha=0.25,
                label="N(0,1)")
    for n, c in zip((2, 3, 12), CATEG[1:]):
        sd = np.sqrt(n / 12)
        axs[1].plot(z, sd * dens_ih(n / 2 + sd * z, n), color=c,
                    label=f"$n={n}$", lw=1.2)
    axs[1].legend(fontsize=7.5)
    axs[1].set_xlabel("$z$")
    axs[1].set_title("$S_n$ padronizada", fontsize=9)
    for a in axs:
        virgula(a)
    fig.tight_layout(w_pad=1.2)
    salvar(fig, "cap06", "convolucao_uniformes")


# ------------------------------------------------------------------
def estatisticas_ordem():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.5))
    n = 5
    x = np.linspace(0, 1, 400)
    rng = np.random.default_rng(7)
    u = np.sort(rng.random((20000, n)), axis=1)
    axs[0].hist(u[:, 1], bins=40, density=True, color=CATEG[1],
                alpha=0.25)
    for k, c in zip(range(1, n + 1), CATEG):
        axs[0].plot(x, beta.pdf(x, k, n - k + 1), color=c,
                    label=f"$U_{{({k})}}$")
    axs[0].legend(fontsize=7, ncol=1)
    axs[0].set_xlabel("$u$")
    axs[0].set_title("densidades de $U_{(k)}$, $n=5$", fontsize=9)
    for m, c in zip((1, 2, 5, 20), CATEG):
        axs[1].plot(x, x ** m, color=c, label=f"$n={m}$")
    axs[1].legend(fontsize=7.5)
    axs[1].set_xlabel("$u$")
    axs[1].set_title(r"fda do máximo: $P(U_{(n)}\leq u)=u^n$",
                     fontsize=9)
    for a in axs:
        virgula(a)
    fig.tight_layout(w_pad=1.2)
    salvar(fig, "cap06", "estatisticas_ordem")


# ------------------------------------------------------------------
def graveto():
    rng = np.random.default_rng(11)
    n = 1200
    u = rng.random((n, 2))
    a = u.min(axis=1)
    c = 1 - u.max(axis=1)
    b = 1 - a - c
    ok = (a < 0.5) & (b < 0.5) & (c < 0.5)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.9))
    for tri in ([(0, 0.5), (0.5, 0.5), (0.5, 1)],
                [(0.5, 0), (0.5, 0.5), (1, 0.5)]):
        axs[0].add_patch(Polygon(tri, fc=COR["secundaria"],
                                 alpha=0.18,
                                 ec=COR["secundaria"]))
    axs[0].scatter(u[~ok, 0], u[~ok, 1], s=3, color=COR["cinza"],
                   alpha=0.45, lw=0)
    axs[0].scatter(u[ok, 0], u[ok, 1], s=4, color=COR["secundaria"],
                   lw=0)
    axs[0].set_aspect("equal")
    axs[0].set_xlabel("$U_1$")
    axs[0].set_ylabel("$U_2$")
    axs[0].set_title("pontos de quebra: área favorável 1/4",
                     fontsize=9)
    virgula(axs[0])
    # simplex (a, b, c) em coordenadas baricêntricas
    V = np.array([[0, 0], [1, 0], [0.5, np.sqrt(3) / 2]])
    P = np.column_stack([a, b, c]) @ V
    axs[1].add_patch(Polygon(V, fc="none", ec=COR["cinza"], lw=1))
    M = np.array([(V[0] + V[1]) / 2, (V[1] + V[2]) / 2,
                  (V[0] + V[2]) / 2])
    axs[1].add_patch(Polygon(M, fc=COR["secundaria"], alpha=0.18,
                             ec=COR["secundaria"]))
    axs[1].scatter(P[~ok, 0], P[~ok, 1], s=3, color=COR["cinza"],
                   alpha=0.45, lw=0)
    axs[1].scatter(P[ok, 0], P[ok, 1], s=4, color=COR["secundaria"],
                   lw=0)
    axs[1].text(-0.07, -0.07, "$a=1$", fontsize=8)
    axs[1].text(0.97, -0.07, "$b=1$", fontsize=8)
    axs[1].text(0.44, 0.9, "$c=1$", fontsize=8)
    axs[1].text(0.5, 0.2, "triângulo", ha="center", fontsize=8,
                color=COR["primaria"])
    axs[1].set_aspect("equal")
    axs[1].axis("off")
    axs[1].set_title("pedaços $(a,b,c)$ no simplex", fontsize=9)
    fig.tight_layout(w_pad=1.0)
    salvar(fig, "cap06", "graveto")


# ------------------------------------------------------------------
def amostra_copulas(n, rng, tau=0.5):
    rho = np.sin(np.pi * tau / 2)
    thc = 2 * tau / (1 - tau)
    thg = 1 / (1 - tau)
    z = rng.standard_normal((n, 2))
    ga = np.column_stack([z[:, 0], rho * z[:, 0]
                          + np.sqrt(1 - rho ** 2) * z[:, 1]])
    w = rng.random((n, 2))
    vc = (w[:, 0] ** (-thc) * (w[:, 1] ** (-thc / (1 + thc)) - 1)
          + 1) ** (-1 / thc)
    cl = norm.ppf(np.column_stack([w[:, 0], vc]))
    a = 1 / thg
    k = rng.random((n, 4))
    th, e0 = np.pi * k[:, 0], -np.log(k[:, 1])
    s = (np.sin(a * th) / np.sin(th) ** (1 / a)
         * (np.sin((1 - a) * th) / e0) ** ((1 - a) / a))
    gu = norm.ppf(np.exp(-(-np.log(k[:, 2:4]) / s[:, None]) ** a))
    return ga, cl, gu


def copulas_marginais():
    rng = np.random.default_rng(8)
    amostras = amostra_copulas(2000, rng)
    fig, axs = plt.subplots(1, 3, figsize=(6.4, 2.35), sharey=True)
    nomes = ["gaussiana", "Clayton", "Gumbel"]
    for ax, r, nome, c in zip(axs, amostras, nomes, CATEG):
        ax.scatter(r[:, 0], r[:, 1], s=2, color=c, alpha=0.5, lw=0)
        bai = (r[:, 0] < -1.8) & (r[:, 1] < -1.8)
        alt = (r[:, 0] > 1.8) & (r[:, 1] > 1.8)
        ax.scatter(r[bai, 0], r[bai, 1], s=7, color=COR["destaque"],
                   lw=0)
        ax.scatter(r[alt, 0], r[alt, 1], s=7, color=COR["primaria"],
                   lw=0)
        for x0 in (-1.8, 1.8):
            ax.axvline(x0, color=COR["cinza"], lw=0.4, ls=":")
            ax.axhline(x0, color=COR["cinza"], lw=0.4, ls=":")
        ax.set_title(f"{nome}: {bai.sum()} quedas, {alt.sum()} altas",
                     fontsize=8)
        ax.set_xlim(-3.8, 3.8)
        ax.set_ylim(-3.8, 3.8)
        ax.set_aspect("equal")
        ax.set_xlabel("$X_1$")
    axs[0].set_ylabel("$X_2$")
    fig.tight_layout(w_pad=0.4)
    salvar(fig, "cap06", "copulas_marginais")


def copulas_caudas():
    tau = 0.5
    rho = np.sin(np.pi * tau / 2)
    thc, thg = 2.0, 2.0
    u = np.logspace(-4, np.log10(0.5), 120)
    a = norm.ppf(u)
    mvn = multivariate_normal([0, 0], [[1, rho], [rho, 1]])
    cg = np.array([mvn.cdf([x, x]) for x in a])
    cc = (2 * u ** (-thc) - 1) ** (-1 / thc)
    cu = u ** (2 ** (1 / thg))
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.5), sharey=True)
    # cauda inferior: P(V <= u | U <= u) = C(u,u)/u
    for y, nome, c in zip([cg / u, cc / u, cu / u],
                          ["gaussiana", "Clayton", "Gumbel"], CATEG):
        axs[0].plot(u, y, color=c, label=nome)
    axs[0].plot(u, u, color=COR["cinza"], ls=":",
                label="independência")
    axs[0].set_xscale("log")
    axs[0].set_xlabel("$u$ (escala log)")
    axs[0].set_title(r"cauda inferior: $P(V\leq u\mid U\leq u)$",
                     fontsize=9)
    axs[0].axhline(2 ** (-1 / thc), color=CATEG[1], lw=0.6, ls="--")
    axs[0].legend(fontsize=7)
    # cauda superior: P(V > 1-u | U > 1-u)
    #   = (1 - 2(1-u) + C(1-u,1-u))/u
    w = 1 - u
    cg2 = np.array([mvn.cdf([x, x]) for x in norm.ppf(w)])
    cc2 = (2 * w ** (-thc) - 1) ** (-1 / thc)
    cu2 = w ** (2 ** (1 / thg))
    for cw, c in zip([cg2, cc2, cu2], CATEG):
        axs[1].plot(u, (1 - 2 * w + cw) / u, color=c)
    axs[1].plot(u, u, color=COR["cinza"], ls=":")
    axs[1].axhline(2 - 2 ** (1 / thg), color=CATEG[2], lw=0.6,
                   ls="--")
    axs[1].set_xscale("log")
    axs[1].set_xlabel("$1-u$ (escala log)")
    axs[1].set_title(r"cauda superior: $P(V>u\mid U>u)$", fontsize=9)
    for a_ in axs:
        virgula(a_, "y")
        a_.set_ylim(0, 1)
    fig.tight_layout(w_pad=1.0)
    salvar(fig, "cap06", "copulas_caudas")


# ------------------------------------------------------------------
def razao_normais():
    rng = np.random.default_rng(9)
    z = rng.standard_normal((100000, 2))
    r = z[:, 0] / z[:, 1]
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.5))
    x = np.linspace(-8, 8, 600)
    axs[0].hist(r[np.abs(r) < 8], bins=120, density=True,
                color=CATEG[0], alpha=0.3,
                weights=np.full((np.abs(r) < 8).sum(),
                                np.mean(np.abs(r) < 8)))
    axs[0].plot(x, 1 / (np.pi * (1 + x ** 2)), color=CATEG[0],
                label="Cauchy")
    axs[0].plot(x, norm.pdf(x), color=CATEG[1], ls="--",
                label="N(0,1)")
    axs[0].legend(fontsize=7.5)
    axs[0].set_xlabel("$r$")
    axs[0].set_title("$R = Z_1/Z_2$", fontsize=9)
    m = np.arange(1, len(r) + 1)
    axs[1].plot(m, np.cumsum(r) / m, color=CATEG[0], lw=1,
                label="média de $R$")
    axs[1].plot(m, np.cumsum(z[:, 0]) / m, color=CATEG[1], lw=1,
                label="média de $Z_1$")
    axs[1].set_xscale("log")
    axs[1].set_ylim(-4, 4)
    axs[1].legend(fontsize=7.5)
    axs[1].set_xlabel("$n$ (escala log)")
    axs[1].set_title("médias acumuladas", fontsize=9)
    for a in axs:
        virgula(a, "y")
    fig.tight_layout(w_pad=1.2)
    salvar(fig, "cap06", "razao_normais")


# ------------------------------------------------------------------
def confiabilidade():
    t = np.linspace(0, 3, 300)
    p = np.exp(-t)
    curvas = [(p ** 3, "série (mín.)"), (p, "um componente"),
              (3 * p ** 2 - 2 * p ** 3, "2-de-3 (mediana)"),
              (1 - (1 - p) ** 3, "paralelo (máx.)")]
    fig, ax = plt.subplots(figsize=(4.6, 2.6))
    for (y, nome), c in zip(curvas, CATEG):
        ax.plot(t, y, color=c, label=nome)
    ax.axvline(0.5, color=COR["cinza"], lw=0.6, ls=":")
    ax.set_xlabel(
        r"tempo $t$ (em unidades da vida média $1/\lambda$)")
    ax.set_ylabel(r"$R(t) = P(T > t)$")
    ax.legend(fontsize=7.5)
    virgula(ax)
    salvar(fig, "cap06", "confiabilidade")


def leilao():
    x = np.linspace(0, 1, 500)
    seg = beta.pdf(x, 4, 2)
    y = x / 0.8
    pri = np.where(x <= 0.8, 5 * y ** 4 / 0.8, 0)
    fig, ax = plt.subplots(figsize=(4.6, 2.5))
    ax.plot(x, seg, color=CATEG[0], label="segundo preço: $V_{(4)}$")
    ax.fill_between(x, seg, color=CATEG[0], alpha=0.12)
    ax.plot(x, pri, color=CATEG[1],
            label=r"primeiro preço: $\frac{4}{5}V_{(5)}$")
    ax.fill_between(x, pri, color=CATEG[1], alpha=0.12)
    ax.axvline(2 / 3, color=COR["cinza"], ls="--", lw=0.8)
    ax.text(0.45, 5.3, "mesma média 2/3", fontsize=8,
            color=COR["cinza"])
    ax.set_xlabel("receita do leiloeiro")
    ax.set_ylabel("densidade")
    ax.legend(fontsize=7.5, loc="upper left")
    virgula(ax)
    salvar(fig, "cap06", "leilao")


# ------------------------------------------------------------------
def fluxo_normalizante():
    c, b = 0.5, 0.5
    rng = np.random.default_rng(10)
    z = rng.standard_normal((1500, 2))
    x = np.column_stack([z[:, 0], z[:, 1] * np.exp(c * z[:, 0])
                         + b * z[:, 0] ** 2])
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.8))
    g = np.linspace(-3.5, 3.5, 300)
    Z1, Z2 = np.meshgrid(g, g)
    axs[0].contour(Z1, Z2, np.exp(-(Z1 ** 2 + Z2 ** 2) / 2), levels=6,
                   colors=COR["primaria"], linewidths=0.8)
    axs[0].scatter(z[:, 0], z[:, 1], s=2, color=CATEG[0], alpha=0.4,
                   lw=0)
    axs[0].set_aspect("equal")
    axs[0].set_title(r"base: $Z\sim\mathrm{N}(\mathbf{0},I)$",
                     fontsize=9)
    axs[0].set_xlabel("$z_1$")
    axs[0].set_ylabel("$z_2$")
    x1 = np.linspace(-3.5, 3.5, 400)
    x2 = np.linspace(-4, 9, 500)
    X1, X2 = np.meshgrid(x1, x2)
    zz2 = (X2 - b * X1 ** 2) * np.exp(-c * X1)
    dens = (np.exp(-(X1 ** 2 + zz2 ** 2) / 2) / (2 * np.pi)
            * np.exp(-c * X1))
    axs[1].scatter(x[:, 0], x[:, 1], s=2, color=CATEG[1], alpha=0.4,
                   lw=0)
    axs[1].contour(X1, X2, dens, levels=[0.005, 0.02, 0.05, 0.1,
                                         0.15],
                   colors=COR["primaria"], linewidths=0.8)
    axs[1].set_xlim(-3.5, 3.5)
    axs[1].set_ylim(-4, 9)
    tit = r"$X=T(Z)$; curvas: $p_Z(T^{-1}x)\,|\det J_{T^{-1}}|$"
    axs[1].set_title(tit, fontsize=8.5)
    axs[1].set_xlabel("$x_1$")
    axs[1].set_ylabel("$x_2$")
    fig.tight_layout(w_pad=1.2)
    salvar(fig, "cap06", "fluxo_normalizante")


# ------------------------------------------------------------------
def frechet_limites():
    """Cópulas W, Pi e M como superfícies em curvas de nível."""
    u = np.linspace(0, 1, 200)
    U, V = np.meshgrid(u, u)
    cs = [np.maximum(U + V - 1, 0), U * V, np.minimum(U, V)]
    tit = [r"$W(u,v)=\max(u+v-1,0)$", r"$\Pi(u,v)=uv$",
           r"$M(u,v)=\min(u,v)$"]
    fig, axs = plt.subplots(1, 3, figsize=(6.4, 2.3), sharey=True)
    for ax, C, t in zip(axs, cs, tit):
        cf = ax.contourf(U, V, C, levels=np.linspace(0, 1, 11),
                         cmap="Blues")
        ax.contour(U, V, C, levels=np.linspace(0.1, 0.9, 9),
                   colors="white", linewidths=0.4)
        ax.set_aspect("equal")
        ax.set_title(t, fontsize=8.5)
        ax.set_xlabel("$u$")
        ax.grid(False)
        virgula(ax)
    axs[0].set_ylabel("$v$")
    axs[0].plot([0, 1], [1, 0], color=COR["destaque"], lw=1.4)
    axs[2].plot([0, 1], [0, 1], color=COR["destaque"], lw=1.4)
    fig.tight_layout(w_pad=0.5)
    salvar(fig, "cap06", "frechet_limites")


if __name__ == "__main__":
    conjunta_marginais()
    normal_bivariada()
    normal_condicional()
    correlacao_zero()
    jacobiano_grade()
    box_muller()
    convolucao_uniformes()
    estatisticas_ordem()
    graveto()
    copulas_marginais()
    copulas_caudas()
    razao_normais()
    confiabilidade()
    leilao()
    fluxo_normalizante()
    frechet_limites()
