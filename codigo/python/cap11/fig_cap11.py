"""Figuras do Cap. 11: O teorema central do limite."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
import matplotlib.pyplot as plt  # noqa: E402
from matplotlib.ticker import FuncFormatter  # noqa: E402
from scipy import stats  # noqa: E402
from comum.estilo_livro import (  # noqa: E402
    COR, CATEG, aplicar_estilo, salvar)

aplicar_estilo()
CAP = "cap11"
VIRG = FuncFormatter(lambda v, _: f"{v:g}".replace(".", ","))


def virgula(ax, eixos="xy"):
    if "x" in eixos:
        ax.xaxis.set_major_formatter(VIRG)
    if "y" in eixos:
        ax.yaxis.set_major_formatter(VIRG)


def normal_ref(ax, x, lw=1.4, rot="N(0,1)"):
    ax.plot(x, stats.norm.pdf(x), color="black", lw=lw, ls="--",
            label=rot, zorder=5)


# --------------------------------------------------------------------
def fig_densidades():
    """Densidade exata da soma padronizada para três modelos."""
    fig, axs = plt.subplots(1, 3, figsize=(6.4, 2.4), sharey=True)
    z = np.linspace(-3.5, 3.5, 701)
    ns = [1, 2, 5, 30]
    # Uniforme: Irwin-Hall
    from math import comb, factorial
    for i, n in enumerate(ns):
        s = n / 2 + z * np.sqrt(n / 12)
        f = np.zeros_like(s)
        for k in range(n + 1):
            pos = np.clip(s - k, 0, None)
            f += (-1) ** k * comb(n, k) * pos ** (n - 1)
        if n > 1:
            f = f / factorial(n - 1)
        else:
            f = ((s >= 0) & (s <= 1)) * 1.0
        f = np.where((s < 0) | (s > n), 0, f)
        axs[0].plot(z, f * np.sqrt(n / 12), color=CATEG[i], lw=1.3,
                    label=f"n = {n}")
    axs[0].set_title("Uniforme(0,1)")
    # Exponencial: Gama
    for i, n in enumerate(ns):
        s = n + z * np.sqrt(n)
        f = stats.gamma.pdf(s, n) * np.sqrt(n)
        axs[1].plot(z, f, color=CATEG[i], lw=1.3, label=f"n = {n}")
    axs[1].set_title("Exponencial(1)")
    # Bernoulli(0,2): binomial reescalada (barras como densidade)
    p = 0.2
    for i, n in enumerate([5, 30, 200]):
        k = np.arange(n + 1)
        sd = np.sqrt(n * p * (1 - p))
        zk = (k - n * p) / sd
        dens = stats.binom.pmf(k, n, p) * sd
        sel = np.abs(zk) < 3.5
        axs[2].step(zk[sel], dens[sel], where="mid",
                    color=CATEG[i + 1], lw=1.1, label=f"n = {n}")
    axs[2].set_title("Bernoulli(0,2)")
    for ax in axs:
        normal_ref(ax, z)
        ax.set_xlim(-3.5, 3.5)
        ax.set_ylim(0, 0.75)
        ax.set_xlabel("z")
        virgula(ax, "y")
    axs[0].set_ylabel("densidade")
    axs[0].legend(fontsize=6.5, loc="upper left")
    axs[1].legend(fontsize=6.5, loc="upper right")
    axs[2].legend(fontsize=6.5, loc="upper right")
    fig.tight_layout()
    salvar(fig, CAP, "tcl_densidades")


def fig_galton():
    """Tabuleiro de Galton simulado: trajetórias e histograma."""
    rng = np.random.default_rng(11)
    L = 12
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.7),
                            gridspec_kw={"width_ratios": [1.1, 1]})
    ax = axs[0]
    for lin in range(L):
        xs = np.arange(-lin, lin + 1, 2)
        ax.plot(xs, np.full_like(xs, -lin), "o", color=COR["cinza"],
                ms=2.5)
    for j in range(6):
        passos = rng.choice([-1, 1], L)
        pos = np.concatenate([[0], np.cumsum(passos)])
        ax.plot(pos, -np.arange(L + 1), color=CATEG[j % 5], lw=1.1,
                alpha=0.9)
    ax.set_title(f"{L} fileiras de pinos: 6 bolinhas")
    ax.set_xlabel("posição (soma de ±1)")
    ax.set_yticks([0, -4, -8, -12], ["0", "4", "8", "12"])
    ax.set_ylabel("fileira")
    ax.grid(False)
    ax = axs[1]
    N = 5000
    S = rng.choice([-1, 1], (N, L)).sum(axis=1)
    vals, cont = np.unique(S, return_counts=True)
    ax.bar(vals, cont / N / 2, width=1.7, color=CATEG[0], alpha=0.85,
           label="5000 bolinhas")
    x = np.linspace(-L, L, 400)
    ax.plot(x, stats.norm.pdf(x, 0, np.sqrt(L)),
            color=COR["destaque"], lw=1.6,
            label=r"$\mathrm{N}(0,\,12)$")
    ax.set_title("Onde as bolinhas caem")
    ax.set_xlabel("posição final")
    ax.set_ylabel("frequência / 2")
    virgula(ax, "y")
    ax.legend(fontsize=7)
    fig.tight_layout()
    salvar(fig, CAP, "tcl_galton")


def fig_lgn_tcl():
    """Duas lentes: a média concentra (LGN); raiz(n) estabiliza."""
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.4))
    x = np.linspace(0, 3, 600)
    z = np.linspace(-3.5, 4.5, 600)
    for i, n in enumerate([4, 16, 64, 256]):
        # média de n Exp(1) ~ Gama(n, taxa n)
        axs[0].plot(x, stats.gamma.pdf(x, n, scale=1 / n),
                    color=CATEG[i], lw=1.2, label=f"n = {n}")
        s = n + z * np.sqrt(n)
        axs[1].plot(z, stats.gamma.pdf(s, n) * np.sqrt(n),
                    color=CATEG[i], lw=1.2, label=f"n = {n}")
    normal_ref(axs[1], z)
    axs[0].axvline(1, color=COR["cinza"], lw=0.8, ls=":")
    axs[0].set_title(r"LGN: densidade de $\bar X_n$")
    axs[0].set_xlabel(r"$\bar X_n$")
    axs[1].set_title(r"TCL: densidade de $\sqrt{n}\,(\bar X_n-1)$")
    axs[1].set_xlabel("z")
    for ax in axs:
        virgula(ax)
        ax.legend(fontsize=6.5)
    fig.tight_layout()
    salvar(fig, CAP, "tcl_lgn_tcl")


def fig_qqplots():
    """QQ-plots normais da média padronizada de exponenciais."""
    rng = np.random.default_rng(2027)
    fig, axs = plt.subplots(1, 4, figsize=(6.4, 1.95), sharey=True)
    R = 2000
    q = stats.norm.ppf((np.arange(1, R + 1) - 0.5) / R)
    for ax, n, c in zip(axs, [1, 5, 30, 200], CATEG):
        m = rng.exponential(1.0, (R, n)).mean(axis=1)
        zs = np.sort((m - 1) * np.sqrt(n))
        ax.plot(q, zs, ".", ms=1.6, color=c)
        ax.plot([-4, 4], [-4, 4], color="black", lw=0.8, ls="--")
        ax.set_xlim(-4, 4)
        ax.set_ylim(-4, 6)
        ax.set_title(f"n = {n}")
        ax.set_xlabel("quantil normal")
    axs[0].set_ylabel("quantil amostral")
    fig.tight_layout()
    salvar(fig, CAP, "tcl_qqplots")


def dk_binom(n, p):
    k = np.arange(n + 1)
    z = (k - n * p) / np.sqrt(n * p * (1 - p))
    F = stats.binom.cdf(k, n, p)
    Fm = F - stats.binom.pmf(k, n, p)
    return max(np.max(np.abs(F - stats.norm.cdf(z))),
               np.max(np.abs(Fm - stats.norm.cdf(z))))


def dk_exp(n):
    z = np.linspace(-6, 6, 24001)
    return np.max(np.abs(stats.gamma.cdf(n + np.sqrt(n) * z, n)
                         - stats.norm.cdf(z)))


def fig_berry_esseen():
    """Distância de Kolmogorov exata versus a cota de Berry-Esseen."""
    C = 0.4748
    ns = np.unique(np.round(np.logspace(0.7, 3.3, 30)).astype(int))
    fig, ax = plt.subplots(figsize=(6.2, 2.7))
    casos = [("Bernoulli(0,5)", 0.5, CATEG[0]),
             ("Bernoulli(0,1)", 0.1, CATEG[1])]
    for rot, p, c in casos:
        d = [dk_binom(n, p) for n in ns]
        rho = p * (1 - p) * (p ** 2 + (1 - p) ** 2)
        b = C * rho / (p * (1 - p)) ** 1.5 / np.sqrt(ns)
        ax.loglog(ns, d, "o-", ms=3, color=c, lw=1.2, label=rot)
        ax.loglog(ns, b, ls="--", color=c, lw=1.0)
    d = [dk_exp(n) for n in ns]
    b = C * (12 / np.e - 2) / np.sqrt(ns)
    ax.loglog(ns, d, "s-", ms=3, color=CATEG[2], lw=1.2,
              label="Exponencial(1)")
    ax.loglog(ns, b, ls="--", color=CATEG[2], lw=1.0)
    ax.text(6, 0.62, "tracejado: cota de Berry–Esseen", fontsize=7,
            color=COR["cinza"])
    ax.set_xlabel("n")
    ax.set_ylabel(r"$\sup_x |F_n(x)-\Phi(x)|$")
    ax.yaxis.set_major_formatter(VIRG)
    ax.legend(fontsize=7, loc="lower left")
    fig.tight_layout()
    salvar(fig, CAP, "tcl_berry_esseen")


def fig_correcao():
    """Correção de continuidade na aproximação normal da binomial."""
    n, p = 20, 0.3
    mu, sd = n * p, np.sqrt(n * p * (1 - p))
    k = np.arange(n + 1)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.5))
    ax = axs[0]
    cores = [CATEG[0] if kk <= 4 else "#BFC8D6" for kk in k]
    ax.bar(k, stats.binom.pmf(k, n, p), width=1.0, color=cores,
           edgecolor="white", lw=0.8)
    x = np.linspace(-0.5, 14, 500)
    ax.plot(x, stats.norm.pdf(x, mu, sd), color=COR["destaque"],
            lw=1.5)
    xs = np.linspace(-0.5, 4.5, 200)
    ax.fill_between(xs, stats.norm.pdf(xs, mu, sd),
                    color=COR["destaque"], alpha=0.25)
    ax.axvline(4.5, color=COR["destaque"], lw=0.9, ls=":")
    ax.text(4.7, 0.185, "4,5", fontsize=7, color=COR["destaque"])
    ax.set_xlim(-0.8, 14)
    ax.set_title(r"$\mathrm{P}(S\leq 4)$, "
                 r"$S\sim\mathrm{Bin}(20;\,0{,}3)$")
    ax.set_xlabel("k")
    virgula(ax, "y")
    ax = axs[1]
    ex = stats.binom.cdf(k, n, p)
    sem = stats.norm.cdf((k - mu) / sd)
    com = stats.norm.cdf((k + 0.5 - mu) / sd)
    ax.axhline(0, color=COR["cinza"], lw=0.7)
    ax.plot(k, sem - ex, "o-", ms=3, color=CATEG[1],
            label="sem correção")
    ax.plot(k, com - ex, "s-", ms=3, color=CATEG[0],
            label="com correção")
    ax.set_xlim(-0.5, 14)
    ax.set_title("erro da aproximação de P(S ≤ k)")
    ax.set_xlabel("k")
    virgula(ax, "y")
    ax.legend(fontsize=7)
    fig.tight_layout()
    salvar(fig, CAP, "tcl_correcao_continuidade")


def fig_falha():
    """Quando o TCL falha: Cauchy e Pareto com alfa < 2."""
    rng = np.random.default_rng(7)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.5))
    ax = axs[0]
    nmax = 5000
    for j in range(4):
        x = rng.standard_cauchy(nmax)
        idx = np.arange(1, nmax + 1)
        ax.plot(idx, np.cumsum(x) / idx, color=CATEG[j], lw=0.9)
    ax.set_xscale("log")
    ax.set_ylim(-8, 8)
    ax.set_title("Média corrente de Cauchy: não sossega")
    ax.set_xlabel("n")
    ax.set_ylabel(r"$\bar X_n$")
    ax = axs[1]
    alfa, n, R = 1.5, 1000, 4000
    x = (rng.pareto(alfa, (R, n)) + 1)
    mu = alfa / (alfa - 1)
    s = (x.sum(axis=1) - n * mu) / n ** (1 / alfa)
    bins = np.linspace(-4, 12, 81)
    ax.hist(s, bins=bins, density=True, color=CATEG[0], alpha=0.8,
            label=r"Pareto $\alpha=1{,}5$, n = 1000")
    zz = np.linspace(-4, 12, 400)
    q1, q3 = np.percentile(s, [25, 75])
    ax.plot(zz, stats.norm.pdf(zz, np.median(s), (q3 - q1) / 1.349),
            color="black", ls="--", lw=1.1,
            label="normal de mesma mediana e IQR")
    ax.set_title(r"Soma centrada / $n^{1/\alpha}$: limite estável")
    ax.set_xlabel("valor padronizado")
    virgula(ax, "y")
    ax.legend(fontsize=6.5)
    fig.tight_layout()
    salvar(fig, CAP, "tcl_falha_cauchy_pareto")


def fig_estabilizacao():
    """Método delta: estabilização de variância."""
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.5))
    ax = axs[0]
    lam = np.linspace(0.5, 30, 300)
    n = 20
    # variâncias exatas pela soma da pmf de S ~ Poi(n lam)
    v1, v2 = [], []
    for L in lam:
        k = np.arange(0, int(n * L + 12 * np.sqrt(n * L) + 30))
        w = stats.poisson.pmf(k, n * L)
        m = k / n
        v1.append(n * np.sum(w * (m - L) ** 2))
        r = np.sqrt(m)
        v2.append(4 * n * (np.sum(w * r ** 2) - np.sum(w * r) ** 2))
    ax.plot(lam, v1, color=CATEG[0],
            label=r"$n\,\mathrm{Var}(\bar X)$")
    ax.plot(lam, v2, color=CATEG[1],
            label=r"$4n\,\mathrm{Var}(\sqrt{\bar X})$")
    ax.set_yscale("log")
    ax.set_title(r"Poisson, n = 20")
    ax.set_xlabel(r"$\lambda$")
    ax.yaxis.set_major_formatter(VIRG)
    ax.legend(fontsize=7)
    ax = axs[1]
    p = np.linspace(0.02, 0.98, 300)
    n = 50
    k = np.arange(n + 1)
    va, vb = [], []
    for pp in p:
        w = stats.binom.pmf(k, n, pp)
        ph = k / n
        va.append(n * (np.sum(w * ph ** 2) - np.sum(w * ph) ** 2))
        t = np.arcsin(np.sqrt(ph))
        vb.append(4 * n * (np.sum(w * t ** 2) - np.sum(w * t) ** 2))
    ax.plot(p, va, color=CATEG[0], label=r"$n\,\mathrm{Var}(\hat p)$")
    ax.plot(p, vb, color=CATEG[1],
            label=r"$4n\,\mathrm{Var}(\arcsin\sqrt{\hat p})$")
    ax.set_title("Binomial, n = 50")
    ax.set_xlabel("p")
    ax.set_ylim(0, 1.3)
    virgula(ax)
    ax.legend(fontsize=7, loc="upper center")
    fig.tight_layout()
    salvar(fig, CAP, "tcl_estabilizacao")


def cobertura(p, n, z=1.959964):
    k = np.arange(n + 1)
    ph = k / n
    hw = z * np.sqrt(ph * (1 - ph) / n)
    c = (ph + z ** 2 / (2 * n)) / (1 + z ** 2 / n)
    hs = z / (1 + z ** 2 / n) * np.sqrt(ph * (1 - ph) / n
                                         + z ** 2 / (4 * n ** 2))
    w = stats.binom.pmf(k, n, p)
    return (np.sum(w * ((ph - hw <= p) & (p <= ph + hw))),
            np.sum(w * ((c - hs <= p) & (p <= c + hs))))


def fig_wald_wilson():
    """Cobertura exata dos intervalos de Wald e de Wilson, n = 50."""
    p = np.linspace(0.005, 0.995, 1500)
    cv = np.array([cobertura(pp, 50) for pp in p])
    fig, ax = plt.subplots(figsize=(6.2, 2.6))
    ax.plot(p, cv[:, 0], color=CATEG[1], lw=0.8, label="Wald")
    ax.plot(p, cv[:, 1], color=CATEG[0], lw=0.8, label="Wilson")
    ax.axhline(0.95, color="black", ls="--", lw=0.9)
    ax.text(0.02, 0.985, "nominal: 0,95", fontsize=7)
    ax.set_ylim(0.6, 1.0)
    ax.set_xlabel("p verdadeiro")
    ax.set_ylabel("cobertura exata")
    ax.set_title("Intervalos de 95% para uma proporção, n = 50")
    virgula(ax)
    ax.legend(fontsize=7, loc="lower center", ncol=2)
    fig.tight_layout()
    salvar(fig, CAP, "tcl_wald_wilson")


def fig_overbooking():
    """Probabilidade de faltar assento versus passagens vendidas."""
    lug, p = 190, 0.92
    m = np.arange(190, 216)
    ex = stats.binom.sf(lug, m, p)
    ap = stats.norm.sf((lug + 0.5 - m * p) / np.sqrt(m * p * (1 - p)))
    fig, ax = plt.subplots(figsize=(6.2, 2.5))
    ax.plot(m, ex, "o-", ms=3, color=CATEG[0], label="binomial exata")
    ax.plot(m, ap, "s--", ms=3, color=CATEG[1],
            label="normal com correção")
    ax.axhline(0.05, color=COR["cinza"], ls=":", lw=0.9)
    ax.axvline(200, color=COR["cinza"], ls=":", lw=0.9)
    ax.text(191, 0.08, "5%", fontsize=7, color=COR["cinza"])
    ax.annotate("200 vendas:\nP = 0,037", xy=(200, 0.0374),
                xytext=(203.5, 0.25), fontsize=7,
                arrowprops=dict(arrowstyle="->", color=COR["cinza"]))
    ax.set_xlabel("passagens vendidas (190 assentos, p = 0,92)")
    ax.set_ylabel("P(faltar assento)")
    virgula(ax, "y")
    ax.legend(fontsize=7, loc="upper left")
    fig.tight_layout()
    salvar(fig, CAP, "tcl_overbooking")


def fig_ab():
    """Poder do teste A/B versus tamanho de amostra por grupo."""
    p1 = 0.10
    za, zb = stats.norm.ppf(0.975), stats.norm.ppf(0.8)
    n = np.logspace(2.5, 5.2, 300)
    fig, ax = plt.subplots(figsize=(6.2, 2.5))
    for i, d in enumerate([0.005, 0.01, 0.02]):
        p2 = p1 + d
        pb = (p1 + p2) / 2
        se0 = np.sqrt(2 * pb * (1 - pb) / n)
        se1 = np.sqrt((p1 * (1 - p1) + p2 * (1 - p2)) / n)
        pw = stats.norm.sf((za * se0 - d) / se1) \
            + stats.norm.cdf((-za * se0 - d) / se1)
        ax.plot(n, pw, color=CATEG[i],
                label=f"efeito {100 * d:.1f} p.p.".replace(".", ","))
        v1 = p1 * (1 - p1) + p2 * (1 - p2)
        nn = ((za * np.sqrt(2 * pb * (1 - pb))
               + zb * np.sqrt(v1)) / d) ** 2
        ax.plot([nn], [0.8], "o", color=CATEG[i], ms=4)
    ax.axhline(0.8, color=COR["cinza"], ls=":", lw=0.9)
    ax.set_xscale("log")
    ax.set_xlabel("usuários por grupo (conversão base 10%)")
    ax.set_ylabel("poder")
    virgula(ax, "y")
    ax.legend(fontsize=7, loc="upper left")
    fig.tight_layout()
    salvar(fig, CAP, "tcl_ab_poder")


def fig_monte_carlo():
    """Estimativa de Monte Carlo com faixa de 95% pelo TCL."""
    rng = np.random.default_rng(3)
    from scipy.special import erf
    I = np.sqrt(np.pi) / 2 * erf(1.0)
    n = 20000
    h = np.exp(-rng.random(n) ** 2)
    k = np.arange(1, n + 1)
    est = np.cumsum(h) / k
    s2 = np.cumsum(h ** 2) / k - est ** 2
    ep = np.sqrt(np.maximum(s2, 0) / k)
    fig, ax = plt.subplots(figsize=(6.2, 2.4))
    sel = k >= 10
    lo, hi = (est - 1.96 * ep)[sel], (est + 1.96 * ep)[sel]
    ax.fill_between(k[sel], lo, hi, color=CATEG[0], alpha=0.2,
                    lw=0, label="IC 95% (TCL)")
    ax.plot(k[sel], est[sel], color=CATEG[0], lw=1.0,
            label="estimativa")
    ax.axhline(I, color=COR["destaque"], ls="--", lw=1.0,
               label="valor exato 0,7468")
    ax.set_xscale("log")
    ax.set_ylim(0.62, 0.86)
    ax.set_xlabel("número de simulações n")
    ax.set_ylabel(r"$\hat I_n$")
    virgula(ax, "y")
    ax.legend(fontsize=7, loc="upper right", ncol=3)
    fig.tight_layout()
    salvar(fig, CAP, "tcl_monte_carlo")


def fig_controle():
    """Gráfico de controle da média; deslocamento na amostra 31."""
    rng = np.random.default_rng(5)
    n, K = 5, 45
    mu, sig = 10.0, 0.4
    medias = np.array(
        [rng.normal(mu + (sig if t >= 30 else 0), sig, n).mean()
         for t in range(K)])
    ls, li = mu + 3 * sig / np.sqrt(n), mu - 3 * sig / np.sqrt(n)
    fig, ax = plt.subplots(figsize=(6.2, 2.4))
    t = np.arange(1, K + 1)
    ax.plot(t, medias, "o-", ms=3, color=CATEG[0], lw=1.0)
    fora = (medias > ls) | (medias < li)
    ax.plot(t[fora], medias[fora], "o", ms=6, color=COR["destaque"],
            label="alarme")
    for y, r in ((ls, "LSC"), (mu, "LC"), (li, "LIC")):
        estilo = "--" if r != "LC" else "-"
        ax.axhline(y, color=COR["cinza"], ls=estilo, lw=0.9)
        ax.text(K + 0.8, y, r, fontsize=7, va="center",
                color=COR["cinza"])
    ax.axvspan(30.5, K + 0.5, color=COR["ouro"], alpha=0.12)
    ax.text(31, li + 0.02, r"média desloca $1\sigma$", fontsize=7)
    ax.set_xlim(0, K + 3)
    ax.set_xlabel("subgrupo (n = 5)")
    ax.set_ylabel(r"$\bar x$ (mm)")
    virgula(ax, "y")
    ax.legend(fontsize=7, loc="upper left")
    fig.tight_layout()
    salvar(fig, CAP, "tcl_controle")


def fig_bootstrap():
    """Distribuição bootstrap da média e da mediana (lognormal)."""
    rng = np.random.default_rng(40)
    n, B = 40, 4000
    x = np.exp(rng.normal(size=n))
    idx = rng.integers(0, n, (B, n))
    mb, md = x[idx].mean(axis=1), np.median(x[idx], axis=1)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.4))
    ax = axs[0]
    ax.hist(mb, bins=50, density=True, color=CATEG[0], alpha=0.8)
    zz = np.linspace(mb.min(), mb.max(), 300)
    ep = x.std(ddof=1) / np.sqrt(n)
    ax.plot(zz, stats.norm.pdf(zz, x.mean(), ep), color="black",
            ls="--", lw=1.1, label="normal do TCL")
    ax.set_title(r"média bootstrap $\bar X^*$")
    ax.legend(fontsize=7)
    ax = axs[1]
    ax.hist(md, bins=50, density=True, color=CATEG[2], alpha=0.8)
    ax.set_title(r"mediana bootstrap $M^*$")
    for ax in axs:
        virgula(ax)
    fig.tight_layout()
    salvar(fig, CAP, "tcl_bootstrap")


def fig_bivariado():
    """TCL bivariado: (média, variância amostral) de exponenciais."""
    rng = np.random.default_rng(9)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.8), sharey=True)
    R = 3000
    # Exp(1): mu=1, sigma2=1, mu3=2, mu4=9 -> Cov limite [[1,2],[2,8]]
    Sig = np.array([[1, 2], [2, 8]])
    for ax, n, c in zip(axs, [10, 400], [CATEG[1], CATEG[0]]):
        x = rng.exponential(1.0, (R, n))
        a = np.sqrt(n) * (x.mean(axis=1) - 1)
        b = np.sqrt(n) * (x.var(axis=1, ddof=1) - 1)
        ax.plot(a, b, ".", ms=1.5, color=c, alpha=0.5)
        w, V = np.linalg.eigh(Sig)
        th = np.linspace(0, 2 * np.pi, 200)
        for r in (1, 2, 3):
            el = (V @ np.diag(np.sqrt(w)) @ np.vstack(
                [np.cos(th), np.sin(th)])) * r
            ax.plot(el[0], el[1], color="black", lw=0.8, ls="--")
        ax.set_title(f"n = {n}")
        ax.set_xlim(-4.5, 4.5)
        ax.set_ylim(-9, 14)
        ax.set_xlabel(r"$\sqrt{n}(\bar X_n-1)$")
    axs[0].set_ylabel(r"$\sqrt{n}(S_n^2-1)$")
    fig.tight_layout()
    salvar(fig, CAP, "tcl_bivariado")


def fig_recordes():
    """Número de recordes em n = 1000 e a aproximação normal."""
    rng = np.random.default_rng(12)
    n, R = 1000, 20000
    k = np.arange(1, n + 1)
    I = rng.random((R, n)) < 1 / k    # indicadores independentes
    rec = I.sum(axis=1)
    m, v = np.sum(1 / k), np.sum(1 / k - 1 / k ** 2)
    fig, ax = plt.subplots(figsize=(6.2, 2.3))
    vals, cont = np.unique(rec, return_counts=True)
    ax.bar(vals, cont / R, width=0.8, color=CATEG[0], alpha=0.85,
           label="simulação (20 000 sequências)")
    x = np.linspace(0, 20, 400)
    ax.plot(x, stats.norm.pdf(x, m, np.sqrt(v)),
            color=COR["destaque"], lw=1.5,
            label=r"$\mathrm{N}(H_n,\ \sum (1/k-1/k^2))$")
    ax.set_xlabel("número de recordes em n = 1000")
    ax.set_ylabel("proporção")
    virgula(ax, "y")
    ax.legend(fontsize=7)
    fig.tight_layout()
    salvar(fig, CAP, "tcl_recordes")


if __name__ == "__main__":
    fig_densidades()
    fig_galton()
    fig_lgn_tcl()
    fig_qqplots()
    fig_berry_esseen()
    fig_correcao()
    fig_falha()
    fig_estabilizacao()
    fig_wald_wilson()
    fig_overbooking()
    fig_ab()
    fig_monte_carlo()
    fig_controle()
    fig_bootstrap()
    fig_bivariado()
    fig_recordes()
