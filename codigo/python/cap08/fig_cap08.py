"""Cap. 8: Figuras (funções geradoras e função característica)."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
import matplotlib.pyplot as plt  # noqa: E402
from matplotlib.ticker import FuncFormatter  # noqa: E402
from scipy.special import gammainc, gammaln  # noqa: E402
from scipy.stats import norm, levy_stable  # noqa: E402
from comum.estilo_livro import (  # noqa: E402
    COR, CATEG, aplicar_estilo, salvar)

aplicar_estilo()
CAP = "cap08"


def virgula(dec=1):
    """Formatador com vírgula decimal."""
    return FuncFormatter(
        lambda v, _: f"{v:.{dec}f}".replace(".", ","))


# ------------------------------------------------------------------
def fc_distribuicoes():
    t = np.linspace(-10, 10, 2001)
    fcs = {
        "N(0,1)": np.exp(-t ** 2 / 2) + 0j,
        "Exp(1)": 1 / (1 - 1j * t),
        "U(-1,1)": np.sinc(t / np.pi) + 0j,
        "Poi(2)": np.exp(2 * (np.exp(1j * t) - 1)),
    }
    fig, axs = plt.subplots(1, 3, figsize=(6.2, 2.4), sharey=True)
    partes = [(np.real, "parte real"), (np.imag, "parte imaginária"),
              (np.abs, r"módulo $|\varphi(t)|$")]
    for ax, (fun, tit) in zip(axs, partes):
        for (nome, v), c in zip(fcs.items(), CATEG):
            ax.plot(t, fun(v), color=c, lw=1.1, label=nome)
        ax.set_title(tit, fontsize=8.5)
        ax.set_xlabel("$t$")
        ax.set_ylim(-1.05, 1.08)
        ax.yaxis.set_major_formatter(virgula(1))
    axs[2].legend(fontsize=6.5, loc="lower center", ncol=2,
                  handlelength=1.2, columnspacing=0.8)
    fig.tight_layout(w_pad=0.6)
    salvar(fig, CAP, "fc_distribuicoes")


def fc_plano_complexo():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.9))
    th = np.linspace(0, 2 * np.pi, 400)
    for ax in axs:
        ax.plot(np.cos(th), np.sin(th), color=COR["cinza"], lw=0.6,
                ls=":")
        ax.set_aspect("equal")
        ax.set_xlim(-1.15, 1.15)
        ax.set_ylim(-1.15, 1.15)
        ax.set_xlabel(r"Re $\varphi(t)$")
        ax.plot([1], [0], "o", color="black", ms=3)
        ax.xaxis.set_major_formatter(virgula(1))
        ax.yaxis.set_major_formatter(virgula(1))
    axs[0].set_ylabel(r"Im $\varphi(t)$")
    t = np.linspace(-30, 30, 6000)
    e = 1 / (1 - 1j * t)
    n2 = np.exp(2j * t - t ** 2 / 8)
    axs[0].plot(e.real, e.imag, color=CATEG[0], label="Exp(1)")
    t2 = np.linspace(-6, 6, 3000)
    n2 = np.exp(2j * t2 - t2 ** 2 / 8)
    axs[0].plot(n2.real, n2.imag, color=CATEG[1], lw=1.1,
                label=r"N(2; $0{,}25$)")
    axs[0].legend(fontsize=7, loc="lower left")
    axs[0].set_title("contínuas: $\\varphi(t)\\to 0$", fontsize=8.5)
    t3 = np.linspace(0, 2 * np.pi, 1000)
    p = np.exp(2 * (np.exp(1j * t3) - 1))
    axs[1].plot(p.real, p.imag, color=CATEG[2], label="Poi(2)")
    b = (0.5 + 0.5 * np.exp(1j * t3)) ** 4
    axs[1].plot(b.real, b.imag, color=CATEG[3], label="Bin(4; 0,5)")
    axs[1].legend(fontsize=7, loc="lower left")
    axs[1].set_title(r"reticuladas: laço fechado, período $2\pi$",
                     fontsize=8.5)
    axs[1].annotate("$t=0$ e $t=2\\pi$", (1, 0), (0.25, 0.55),
                    fontsize=7, arrowprops=dict(arrowstyle="->",
                                                lw=0.6))
    fig.tight_layout()
    salvar(fig, CAP, "fc_plano_complexo")


# ------------------------------------------------------------------
def fgp_ponto_fixo():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.8))
    s = np.linspace(0, 1, 300)
    ax = axs[0]
    ax.plot(s, s, color=COR["cinza"], lw=0.8, ls="--")
    for m, c in zip([0.7, 1.0, 1.6], CATEG):
        G = np.exp(m * (s - 1))
        ax.plot(s, G, color=c, label=f"$m = {m}$".replace(".", "{,}"))
    q = 0.0
    for _ in range(500):
        q = np.exp(1.6 * (q - 1))
    ax.plot([q], [q], "o", color=CATEG[2], ms=4)
    ax.annotate(f"$q = {q:.3f}$".replace(".", "{,}"), (q, q),
                (0.45, 0.78), fontsize=7.5,
                arrowprops=dict(arrowstyle="->", lw=0.6))
    ax.set_xlabel("$s$")
    ax.set_ylabel("$G(s)$")
    ax.set_title("filhos Poisson($m$)", fontsize=8.5)
    ax.legend(fontsize=7, loc="upper left")
    for a in axs:
        a.set_xlim(0, 1)
        a.set_ylim(0, 1)
        a.xaxis.set_major_formatter(virgula(1))
        a.yaxis.set_major_formatter(virgula(1))
    # teia de aranha (Lotka)
    p0, c = 0.4825, 0.5893
    b = (1 - p0) * (1 - c)

    def G(x):
        return p0 + b * x / (1 - c * x)
    ax = axs[1]
    ax.plot(s, s, color=COR["cinza"], lw=0.8, ls="--")
    ax.plot(s, G(s), color=CATEG[0], label="Lotka (1931)")
    x = 0.0
    for _ in range(12):
        y = G(x)
        ax.plot([x, x], [x, y], color=COR["destaque"], lw=0.7)
        ax.plot([x, y], [y, y], color=COR["destaque"], lw=0.7)
        x = y
    ax.plot([p0 / c], [p0 / c], "o", color=CATEG[0], ms=4)
    ax.annotate(r"$q = p_0/c \approx 0{,}819$", (p0 / c, p0 / c),
                (0.35, 0.9), fontsize=7.5,
                arrowprops=dict(arrowstyle="->", lw=0.6))
    ax.set_xlabel("$s$")
    ax.set_title(r"iteração $q_n = G(q_{n-1})$, $q_0 = 0$",
                 fontsize=8.5)
    ax.legend(fontsize=7, loc="lower right")
    fig.tight_layout()
    salvar(fig, CAP, "fgp_ponto_fixo")


def gw_trajetorias():
    rng = np.random.default_rng(8)
    m, ger, R = 1.5, 20, 40
    Z = np.zeros((R, ger + 1), dtype=float)
    Z[:, 0] = 1
    for r in range(R):
        for n in range(ger):
            Z[r, n + 1] = rng.poisson(m, int(Z[r, n])).sum() \
                if Z[r, n] > 0 else 0
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    gens = np.arange(ger + 1)
    for r in range(R):
        viva = Z[r, -1] > 0
        cor = CATEG[0] if viva else CATEG[1]
        zz = Z[r].copy()
        k = np.argmax(zz == 0) if not viva else ger + 1
        axs[0].plot(gens[:k + 1], np.maximum(zz[:k + 1], 0.25),
                    color=cor, lw=0.8, alpha=0.75)
        if viva:
            axs[1].plot(gens, Z[r] / m ** gens, color=CATEG[0],
                        lw=0.8, alpha=0.75)
    axs[0].set_yscale("log")
    axs[0].set_yticks([0.25, 1, 10, 100, 1000])
    axs[0].set_yticklabels(["0", "1", "10", "100", "1000"])
    axs[0].set_xlabel("geração $n$")
    axs[0].set_ylabel("$Z_n$")
    ext = np.mean(Z[:, -1] == 0)
    axs[0].set_title(f"Poisson(1,5): {int(ext * R)} de {R} extintas"
                     " (q = 0,417)", fontsize=8.5)
    axs[1].set_xlabel("geração $n$")
    axs[1].set_ylabel(r"$W_n = Z_n / m^n$")
    axs[1].set_title("linhagens sobreviventes: $W_n$ estabiliza",
                     fontsize=8.5)
    axs[1].yaxis.set_major_formatter(virgula(1))
    fig.tight_layout()
    salvar(fig, CAP, "gw_trajetorias")


def extincao_r0():
    R0 = np.linspace(0.5, 5, 300)

    def q_de(G):
        q = 0.0
        for _ in range(3000):
            q = G(q)
        return q
    fig, ax = plt.subplots(figsize=(6.2, 2.6))
    casos = [(0.1, "BN, $k = 0{,}1$"), (0.5, "BN, $k = 0{,}5$"),
             (1.0, "geométrica ($k = 1$)"),
             (None, "Poisson ($k=\\infty$)")]
    for (k, nome), c in zip(casos, CATEG):
        if k is None:
            q = [q_de(lambda s, r=r: np.exp(r * (s - 1))) for r in R0]
        else:
            q = [q_de(lambda s, r=r: (1 + r * (1 - s) / k) ** (-k))
                 for r in R0]
        ax.plot(R0, q, color=c, label=nome)
    ax.axvline(1.63, color=COR["cinza"], lw=0.7, ls=":")
    ax.text(1.68, 0.05, "SARS ($R_0 = 1{,}63$)", fontsize=7,
            color=COR["cinza"])
    ax.set_xlabel("número básico de reprodução $R_0$")
    ax.set_ylabel("P(cadeia se extingue)")
    ax.xaxis.set_major_formatter(virgula(1))
    ax.yaxis.set_major_formatter(virgula(1))
    ax.legend(fontsize=7.5, loc="upper right")
    ax.set_ylim(0, 1.03)
    fig.tight_layout()
    salvar(fig, CAP, "extincao_r0")


# ------------------------------------------------------------------
def inversao_densidade():
    w, mu, s = 0.6, 1.5, 0.6
    t = np.linspace(0, 10, 4001)
    phi = np.exp(-s ** 2 * t ** 2 / 2) * (
        w * np.exp(-1j * mu * t) + (1 - w) * np.exp(1j * mu * t))
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    axs[0].plot(t, np.abs(phi), color=CATEG[0],
                label=r"$|\varphi(t)|$")
    axs[0].plot(t, phi.real, color=CATEG[2], lw=1.0,
                label=r"Re $\varphi(t)$")
    axs[0].axhline(0, color=COR["cinza"], lw=0.5)
    axs[0].set_xlabel("frequência $t$")
    axs[0].legend(fontsize=7)
    axs[0].set_xlim(0, 8)
    axs[0].set_title("a mistura vista em frequências", fontsize=8.5)
    axs[0].yaxis.set_major_formatter(virgula(1))
    x = np.linspace(-4, 4, 400)

    def nd(z):
        return np.exp(-z ** 2 / 2) / np.sqrt(2 * np.pi)
    dens = (w * nd((x + mu) / s) + (1 - w) * nd((x - mu) / s)) / s
    axs[1].fill_between(x, dens, color=COR["fundo"], lw=0)
    axs[1].plot(x, dens, color="black", lw=1.6, label="exata")
    for T, c in zip([1, 2, 4], [CATEG[1], CATEG[3], CATEG[0]]):
        tt = np.linspace(0, T, 3001)
        h = tt[1] - tt[0]
        f = []
        for xi in x:
            g = np.exp(-s ** 2 * tt ** 2 / 2) * (
                w * np.cos(tt * (xi + mu))
                + (1 - w) * np.cos(tt * (xi - mu)))
            f.append(h * (g.sum() - 0.5 * (g[0] + g[-1])) / np.pi)
        axs[1].plot(x, f, color=c, lw=1.0, ls="--" if T < 4 else "-",
                    label=f"$|t|\\leq {T}$")
    axs[1].set_xlabel("$x$")
    axs[1].set_title("inversão truncada", fontsize=8.5)
    axs[1].legend(fontsize=7, loc="upper right")
    axs[1].yaxis.set_major_formatter(virgula(1))
    fig.tight_layout()
    salvar(fig, CAP, "inversao_densidade")


def fc_binomial_normal():
    p = 0.3
    t = np.linspace(0, 6, 800)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    for n, c in zip([5, 20, 100], CATEG):
        sd = np.sqrt(n * p * (1 - p))
        fc = (np.exp(-1j * t * n * p / sd)
              * (1 - p + p * np.exp(1j * t / sd)) ** n)
        axs[0].plot(t, fc.real, color=c, lw=1.0, label=f"$n = {n}$")
    axs[0].plot(t, np.exp(-t ** 2 / 2), color="black", lw=1.6,
                ls="--", label=r"$e^{-t^2/2}$")
    axs[0].set_xlabel("$t$")
    axs[0].set_ylabel(r"Re $\varphi_n(t)$")
    axs[0].legend(fontsize=7)
    axs[0].yaxis.set_major_formatter(virgula(1))
    axs[0].set_title("Bin($n$; 0,3) padronizada", fontsize=8.5)
    ns = np.unique(np.round(np.logspace(1, 4, 25)).astype(int))
    tt = np.linspace(0, 3, 601)
    err = []
    for n in ns:
        sd = np.sqrt(n * p * (1 - p))
        fc = (np.exp(-1j * tt * n * p / sd)
              * (1 - p + p * np.exp(1j * tt / sd)) ** n)
        err.append(np.max(np.abs(fc - np.exp(-tt ** 2 / 2))))
    axs[1].loglog(ns, err, "o", color=CATEG[0], ms=3)
    axs[1].loglog(ns, 0.1687 / np.sqrt(ns), color=COR["destaque"],
                  lw=1.0, label=r"$0{,}169/\sqrt{n}$")
    axs[1].set_xlabel("$n$")
    axs[1].set_ylabel(r"$\sup_{|t|\leq 3}|\varphi_n-\varphi|$")
    axs[1].legend(fontsize=7)
    axs[1].set_title("o erro cai como $n^{-1/2}$", fontsize=8.5)
    fig.tight_layout()
    salvar(fig, CAP, "fc_binomial_normal")


def estaveis():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    x = np.linspace(-6, 6, 1201)
    axs[0].plot(x, norm.pdf(x, scale=np.sqrt(2)), color=CATEG[0],
                label=r"normal ($\alpha = 2$)")
    axs[0].plot(x, 1 / (np.pi * (1 + x ** 2)), color=CATEG[1],
                label=r"Cauchy ($\alpha = 1$)")
    xp = x[x > 0]
    lev = np.exp(-1 / (2 * xp)) / np.sqrt(2 * np.pi * xp ** 3)
    axs[0].plot(xp, lev, color=CATEG[2],
                label=r"Lévy ($\alpha = 1/2$)")
    axs[0].set_xlabel("$x$")
    axs[0].set_title("três estáveis com densidade explícita",
                     fontsize=8.5)
    axs[0].legend(fontsize=7)
    axs[0].yaxis.set_major_formatter(virgula(1))
    xl = np.logspace(0, 2, 60)
    for a, c in zip([0.5, 1.0, 1.5, 2.0], CATEG):
        if a == 2.0:
            f = norm.pdf(xl, scale=np.sqrt(2))
        else:
            f = levy_stable.pdf(xl, a, 0.0)
        txt = f"{a}".replace(".", ",")
        axs[1].loglog(xl, f, color=c, label=f"$\\alpha = {txt}$")
    axs[1].set_ylim(1e-7, 1)
    axs[1].set_xlabel("$x$")
    axs[1].set_ylabel("densidade")
    axs[1].set_title(r"caudas $\propto x^{-(1+\alpha)}$, simétricas",
                     fontsize=8.5)
    axs[1].legend(fontsize=7, loc="lower left")
    fig.tight_layout()
    salvar(fig, CAP, "estaveis")


def lognormal_heyde():
    x = np.linspace(0.005, 5, 1500)
    f = np.exp(-np.log(x) ** 2 / 2) / (x * np.sqrt(2 * np.pi))
    fig, ax = plt.subplots(figsize=(6.2, 2.5))
    ax.plot(x, f, color="black", lw=1.6, label="lognormal")
    for e, c in [(0.5, CATEG[0]), (-0.5, CATEG[1])]:
        fe = f * (1 + e * np.sin(2 * np.pi * np.log(x)))
        ax.plot(x, fe, color=c,
                lw=1.0,
                label=f"$\\varepsilon = {e}$".replace(".", "{,}"))
    ax.set_xlabel("$x$")
    ax.set_ylabel("densidade")
    ax.set_title(r"$f(x)\,[1+\varepsilon\sin(2\pi\log x)]$:"
                 r" os mesmos momentos $E X^k = e^{k^2/2}$",
                 fontsize=8.5)
    ax.legend(fontsize=7.5)
    ax.xaxis.set_major_formatter(virgula(0))
    ax.yaxis.set_major_formatter(virgula(1))
    fig.tight_layout()
    salvar(fig, CAP, "lognormal_heyde")


def risco_coletivo():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.7))
    lam, y = 3.0, np.array([0.30, 0.25, 0.20, 0.15, 0.10])
    j = np.arange(1, 6)
    smax = 40
    f = np.zeros(smax + 1)
    f[0] = np.exp(-lam)
    for s in range(1, smax + 1):
        jj = j[j <= s]
        f[s] = lam / s * np.sum(jj * y[jj - 1] * f[s - jj])
    ss = np.arange(smax + 1)
    axs[0].vlines(ss, 0, f, color=CATEG[0], lw=2.0)
    xx = np.linspace(-2, 30, 300)
    axs[0].plot(xx, norm.pdf(xx, 7.5, np.sqrt(24)),
                color=COR["destaque"],
                lw=1.0, label="normal (mesma média e var.)")
    axs[0].axvline(23, color=COR["cinza"], ls=":", lw=0.8)
    axs[0].text(23.4, 0.06, "VaR$_{99,5\\%}$\n= 23", fontsize=7,
                color=COR["cinza"])
    axs[0].set_xlim(-1, 30)
    axs[0].set_xlabel("perda anual $S$ (R\\$ 10 mil)")
    axs[0].set_title("Poisson composta (Panjer)", fontsize=8.5)
    axs[0].legend(fontsize=6.5, loc="upper right")
    axs[0].yaxis.set_major_formatter(virgula(2))
    # Poisson-gama: caudas
    lam, a, th = 10.0, 0.5, 2.0
    mY = [th ** r * np.exp(gammaln(a + r) - gammaln(a))
          for r in range(5)]
    k1, k2, k3, k4 = (lam * mY[r] for r in range(1, 5))
    g1, g2 = k3 / k2 ** 1.5, k4 / k2 ** 2
    npo = np.arange(1, 121)
    wp = np.exp(-lam + npo * np.log(lam) - gammaln(npo + 1))
    x = np.linspace(12, 40, 120)
    ex = np.array([1 - np.exp(-lam) - np.sum(wp * gammainc(npo * a,
                                                           xi / th))
                   for xi in x])
    z = (x - k1) / np.sqrt(k2)
    corr = (g1 / 6 * (z ** 2 - 1) + g2 / 24 * (z ** 3 - 3 * z)
            + g1 ** 2 / 72 * (z ** 5 - 10 * z ** 3 + 15 * z))
    edg = 1 - (norm.cdf(z) - norm.pdf(z) * corr)
    u = (1 - (lam * a * th / x) ** (1 / (a + 1))) / th
    K = lam * ((1 - th * u) ** (-a) - 1)
    K2 = lam * a * (a + 1) * th ** 2 * (1 - th * u) ** (-a - 2)
    w = np.sign(u) * np.sqrt(2 * (u * x - K))
    v = u * np.sqrt(K2)
    sela = 1 - (norm.cdf(w) - norm.pdf(w) * (1 / v - 1 / w))
    axs[1].semilogy(x, ex, color="black", lw=2.2, label="exata")
    axs[1].semilogy(x, norm.sf(z), color=COR["destaque"], lw=1.0,
                    label="normal")
    ok = edg > 0
    axs[1].semilogy(x[ok], edg[ok], color=CATEG[3], lw=1.0, ls="--",
                    label="Edgeworth")
    axs[1].semilogy(x, sela, color=CATEG[2], lw=1.0, ls=(0, (1, 1.2)),
                    label="ponto de sela")
    axs[1].set_ylim(1e-6, 0.3)
    axs[1].set_xlabel("$x$")
    axs[1].set_ylabel("$P(S > x)$")
    axs[1].set_title("Poisson(10)-gama: caudas", fontsize=8.5)
    axs[1].legend(fontsize=6.5, loc="lower left")
    fig.tight_layout()
    salvar(fig, CAP, "risco_coletivo")


def cauchy_medias():
    rng = np.random.default_rng(2027)
    n = np.arange(1, 10001)
    fig, ax = plt.subplots(figsize=(6.2, 2.5))
    for k in range(3):
        c = rng.standard_cauchy(n.size)
        ax.plot(n, np.cumsum(c) / n, color=CATEG[1], lw=0.8,
                label="Cauchy" if k == 0 else None)
        z = rng.standard_normal(n.size)
        ax.plot(n, np.cumsum(z) / n, color=CATEG[0], lw=0.8,
                label="normal" if k == 0 else None)
    ax.set_xscale("log")
    ax.axhline(0, color=COR["cinza"], lw=0.5)
    ax.set_ylim(-4, 4)
    ax.set_xlabel("$n$")
    ax.set_ylabel(r"$\bar X_n$")
    ax.set_title("médias acumuladas: a de Cauchy nunca se acalma",
                 fontsize=8.5)
    ax.legend(fontsize=7.5)
    fig.tight_layout()
    salvar(fig, CAP, "cauchy_medias")


if __name__ == "__main__":
    fc_distribuicoes()
    fc_plano_complexo()
    fgp_ponto_fixo()
    gw_trajetorias()
    extincao_r0()
    inversao_densidade()
    fc_binomial_normal()
    estaveis()
    lognormal_heyde()
    risco_coletivo()
    cauchy_medias()
