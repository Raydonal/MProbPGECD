"""Cap. 5: Figuras do atlas de modelos probabilísticos."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import matplotlib.pyplot as plt  # noqa: E402
import numpy as np  # noqa: E402
from matplotlib.ticker import FuncFormatter  # noqa: E402
from scipy import stats  # noqa: E402
from comum.estilo_livro import (  # noqa: E402
    COR, CATEG, aplicar_estilo, salvar)

aplicar_estilo()
CAP = "cap05"
VIRG = FuncFormatter(lambda v, _: f"{v:g}".replace(".", ","))


def virg(ax, eixos="xy"):
    if "x" in eixos:
        ax.xaxis.set_major_formatter(VIRG)
    if "y" in eixos:
        ax.yaxis.set_major_formatter(VIRG)


def hastes(ax, k, f, cor, rot=None, desl=0.0, larg=0.35):
    ax.vlines(k + desl, 0, f, color=cor, lw=2.2, label=rot)
    ax.plot(k + desl, f, "o", color=cor, ms=3)


def bernoulli_filhas():
    fig, axs = plt.subplots(2, 2, figsize=(6.2, 4.4))
    k = np.arange(0, 21)
    ax = axs[0, 0]
    for i, p in enumerate([0.1, 0.3, 0.6]):
        hastes(ax, k, stats.binom.pmf(k, 20, p), CATEG[i],
               f"p = {p:g}".replace(".", ","), desl=(i - 1) * 0.25)
    ax.set_title(r"Binomial(20, $p$): sucessos em 20 ensaios")
    ax.legend(fontsize=7)
    ax = axs[0, 1]
    kk = np.arange(1, 16)
    for i, p in enumerate([0.15, 0.3, 0.6]):
        hastes(ax, kk, stats.geom.pmf(kk, p), CATEG[i],
               f"p = {p:g}".replace(".", ","), desl=(i - 1) * 0.25)
    ax.set_title(r"Geométrica($p$): ensaios até o 1º sucesso")
    ax.legend(fontsize=7)
    ax = axs[1, 0]
    k3 = np.arange(0, 31)
    for i, r in enumerate([1, 3, 8]):
        hastes(ax, k3, stats.nbinom.pmf(k3, r, 0.35), CATEG[i],
               f"r = {r}", desl=(i - 1) * 0.25)
    ax.set_title(r"BN($r$; 0,35): fracassos antes do $r$-ésimo")
    ax.legend(fontsize=7)
    ax = axs[1, 1]
    k4 = np.arange(0, 11)
    hastes(ax, k4, stats.hypergeom.pmf(k4, 30, 12, 10), CATEG[0],
           "Hip(N=30, D=12, n=10)", desl=-0.15)
    hastes(ax, k4, stats.binom.pmf(k4, 10, 0.4), CATEG[1],
           "Bin(10; 0,4)", desl=0.15)
    ax.set_title("Sem reposição × com reposição")
    ax.legend(fontsize=7)
    for ax in axs.flat:
        ax.set_ylabel("prob.")
        virg(ax, "y")
    fig.tight_layout()
    salvar(fig, CAP, "bernoulli_filhas")


def poisson_binomial():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    lam = 4.5
    k = np.arange(0, 14)
    ax = axs[0]
    for i, n in enumerate([9, 20]):
        hastes(ax, k, stats.binom.pmf(k, n, lam / n), CATEG[i + 1],
               f"Bin({n}; 4,5/{n})", desl=(i - 1) * 0.25)
    hastes(ax, k, stats.poisson.pmf(k, lam), CATEG[0], "Poi(4,5)",
           desl=0.25)
    ax.set_xlabel("k")
    ax.set_ylabel("prob.")
    ax.legend(fontsize=7)
    virg(ax, "y")
    ax = axs[1]
    ns = np.unique(np.logspace(1, 4, 30).astype(int))
    kk = np.arange(0, 151)
    poi = stats.poisson.pmf(kk, lam)
    d = [0.5 * np.abs(stats.binom.pmf(kk, n, lam / n) - poi).sum()
         for n in ns]
    ax.loglog(ns, d, color=CATEG[0], label="distância exata")
    ax.loglog(ns, lam**2 / ns, "--", color=CATEG[1],
              label=r"Le Cam $\lambda^2/n$")
    ax.loglog(ns, (1 - np.exp(-lam)) * lam / ns, ":", color=CATEG[2],
              label=r"Barbour–Hall")
    ax.set_xlabel("n")
    ax.set_ylabel(r"$d_{TV}$")
    ax.legend(fontsize=7)
    fig.tight_layout()
    salvar(fig, CAP, "poisson_binomial")


def dados_classicos():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    dados = [("Bortkiewicz: mortes por coice", [109, 65, 22, 3, 1]),
             ("Rutherford–Geiger: partículas α",
              [57, 203, 383, 525, 532, 408, 273, 139, 45, 27, 10,
               4, 0, 1, 1])]
    for ax, (tit, c) in zip(axs, dados):
        c = np.array(c)
        k = np.arange(len(c))
        m = (k * c).sum() / c.sum()
        ax.bar(k, c, color=CATEG[0], alpha=0.75, width=0.7,
               label="observado")
        ax.plot(k, c.sum() * stats.poisson.pmf(k, m), "o-",
                color=CATEG[1], ms=4, lw=1.2,
                label=f"Poisson ({m:.2f})".replace(".", ","))
        ax.set_title(tit, fontsize=9)
        ax.set_xlabel("k")
        ax.legend(fontsize=7)
    axs[0].set_ylabel("frequência")
    fig.tight_layout()
    salvar(fig, CAP, "dados_classicos")


def gols_bahia():
    # repete a simulação do exemplo 05 com numpy (apenas ilustrativa)
    rng = np.random.default_rng(2027)
    gols = np.zeros(3800, dtype=int)
    for j in range(3800):
        for _ in range(2):
            nch = 8 + rng.integers(0, 10)
            q = 0.02 + 0.24 * rng.random(nch)**2
            gols[j] += (rng.random(nch) < q).sum()
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.7),
                            gridspec_kw={"width_ratios": [1.2, 1]})
    ax = axs[0]
    k = np.arange(0, 10)
    fr = np.array([np.mean(gols == i) for i in k])
    ax.bar(k, fr, color=CATEG[0], alpha=0.75, width=0.7,
           label="finalizações simuladas")
    ax.plot(k, stats.poisson.pmf(k, gols.mean()), "o-",
            color=CATEG[1],
            ms=4, lw=1.2, label="Poisson, mesma média")
    ax.set_xlabel("total de gols na partida")
    ax.set_ylabel("proporção")
    ax.legend(fontsize=7)
    virg(ax, "y")
    ax = axs[1]
    pc = stats.poisson.pmf(np.arange(6), 1.5)
    pf = stats.poisson.pmf(np.arange(6), 1.0)
    P = np.outer(pc, pf)
    ax.imshow(P, cmap="Blues", origin="lower")
    ax.grid(False)
    for i in range(6):
        for j in range(6):
            ax.text(j, i, f"{100 * P[i, j]:.1f}".replace(".", ","),
                    ha="center", va="center", fontsize=6,
                    color="white" if P[i, j] > 0.07 else "#222222")
    ax.set_xlabel("gols do visitante")
    ax.set_ylabel("gols do Bahia")
    ax.set_title("placar (%)", fontsize=9)
    fig.tight_layout()
    salvar(fig, CAP, "gols_bahia")


def falta_memoria():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    t = np.linspace(0.001, 3, 400)
    c = 1 / 0.886226925
    hz = {"Exp(1)": np.ones_like(t),
          "Weibull(k = 2)": 2 * t / c**2,
          "Weibull(k = 0,5)": 0.5 * t**(-0.5),
          "Lomax(3; 2)": 3 / (2 + t)}
    for i, (nome, h) in enumerate(hz.items()):
        axs[0].plot(t, h, color=CATEG[i], label=nome)
    axs[0].set_ylim(0, 3)
    axs[0].set_xlabel("idade t")
    axs[0].set_title("taxa de falha h(t)", fontsize=9)
    axs[0].legend(fontsize=7)
    s = np.linspace(0, 3, 200)
    w = stats.weibull_min(2, scale=c)
    mrl_w = [w.expect(lambda x, s0=s0: x - s0, lb=s0,
                      conditional=True)
             for s0 in s]
    axs[1].plot(s, np.ones_like(s), color=CATEG[0], label="Exp(1)")
    axs[1].plot(s, mrl_w, color=CATEG[1], label="Weibull(k = 2)")
    axs[1].plot(s, (2 + s) / 2, color=CATEG[3], label="Lomax(3; 2)")
    axs[1].set_xlabel("idade s")
    axs[1].set_title(r"vida residual média E$[T-s\,|\,T>s]$",
                     fontsize=9)
    axs[1].legend(fontsize=7)
    for ax in axs:
        virg(ax)
    fig.tight_layout()
    salvar(fig, CAP, "falta_memoria")


def soma_exponenciais():
    rng = np.random.default_rng(5)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    ax = axs[0]
    for i in range(4):
        tt = np.cumsum(rng.exponential(1, 12))
        tt = tt[tt < 10]
        ax.plot(tt, np.full_like(tt, i), "|", color=CATEG[i], ms=12,
                mew=1.8)
        ax.hlines(i, 0, 10, color="#BBBBBB", lw=0.6)
        if len(tt) >= 3:
            ax.plot(tt[2], i, "o", mfc="none", mec="#222222", ms=9)
    ax.set_yticks([])
    ax.set_xlabel("tempo")
    ax.set_title("4 trajetórias; círculo: 3ª chegada", fontsize=9)
    ax.grid(False)
    ax = axs[1]
    x = np.linspace(0, 20, 400)
    for i, k in enumerate([1, 2, 5, 10]):
        amo = rng.exponential(1, (20000, k)).sum(axis=1)
        ax.hist(amo, bins=60, range=(0, 20), density=True,
                color=CATEG[i], alpha=0.25)
        ax.plot(x, stats.gamma.pdf(x, k), color=CATEG[i],
                label=f"k = {k}")
    ax.set_ylim(0, 0.6)
    ax.set_xlabel("soma de k exponenciais(1)")
    ax.set_title("histograma × densidade Gama(k, 1)", fontsize=9)
    ax.legend(fontsize=7)
    virg(ax, "y")
    fig.tight_layout()
    salvar(fig, CAP, "soma_exponenciais")


def pronto_socorro():
    rng = np.random.default_rng(11)
    lam = 6
    t = np.cumsum(rng.exponential(1 / lam, 8000))
    t = t[t < 1000]
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6),
                            gridspec_kw={"width_ratios": [1.3, 1]})
    ax = axs[0]
    tt = t[t < 4]
    ax.vlines(tt, 0, 1, color=CATEG[0], lw=1)
    for h in range(1, 4):
        ax.axvline(h, color=COR["destaque"], ls="--", lw=0.8)
    for h in range(4):
        n = np.sum((tt >= h) & (tt < h + 1))
        ax.text(h + 0.5, 1.08, f"{n}", ha="center", fontsize=8)
    ax.set_ylim(0, 1.2)
    ax.set_yticks([])
    ax.set_xlabel("horas do plantão")
    ax.set_title("chegadas (número por hora acima)", fontsize=9)
    ax.grid(False)
    ax = axs[1]
    N = np.bincount(np.floor(t).astype(int), minlength=1000)
    k = np.arange(0, 16)
    ax.bar(k, [np.mean(N == i) for i in k], color=CATEG[0],
           alpha=0.75,
           width=0.7, label="1000 horas")
    ax.plot(k, stats.poisson.pmf(k, lam), "o-", color=CATEG[1],
            ms=3.5,
            lw=1.2, label="Poi(6)")
    ax.set_xlabel("pacientes por hora")
    ax.legend(fontsize=7)
    virg(ax, "y")
    fig.tight_layout()
    salvar(fig, CAP, "pronto_socorro")


def galeria_continuas():
    fig, axs = plt.subplots(2, 3, figsize=(6.2, 4.2))
    x = np.linspace(0.001, 8, 400)
    ax = axs[0, 0]
    for i, a in enumerate([0.7, 1, 2, 5]):
        ax.plot(x, stats.gamma.pdf(x, a), color=CATEG[i],
                label=f"α = {a:g}".replace(".", ","))
    ax.set_ylim(0, 1.2)
    ax.set_title(r"Gama($\alpha$, 1)", fontsize=9)
    ax = axs[0, 1]
    u = np.linspace(0.002, 0.998, 400)
    for i, (a, b) in enumerate([(0.5, 0.5), (1, 1), (2, 5), (5, 2),
                                (8, 8)]):
        ax.plot(u, stats.beta.pdf(u, a, b), color=CATEG[i],
                label=f"({a:g}, {b:g})".replace(".", ","))
    ax.set_ylim(0, 4)
    ax.set_title(r"Beta($a$, $b$)", fontsize=9)
    ax = axs[0, 2]
    xx = np.linspace(0.001, 3, 400)
    for i, k in enumerate([0.5, 1, 2, 4]):
        ax.plot(xx, stats.weibull_min.pdf(xx, k), color=CATEG[i],
                label=f"k = {k:g}".replace(".", ","))
    ax.set_ylim(0, 2)
    ax.set_title(r"Weibull($k$, 1)", fontsize=9)
    ax = axs[1, 0]
    z = np.linspace(-5, 7, 400)
    for i, (m, s) in enumerate([(0, 1), (0, 2), (2, 0.6)]):
        ax.plot(z, stats.norm.pdf(z, m, s), color=CATEG[i],
                label=f"({m:g}, {s:g})".replace(".", ","))
    ax.set_title(r"Normal($\mu$, $\sigma$)", fontsize=9)
    ax = axs[1, 1]
    xl = np.linspace(0.001, 5, 400)
    for i, s in enumerate([0.25, 0.5, 1, 1.5]):
        ax.plot(xl, stats.lognorm.pdf(xl, s), color=CATEG[i],
                label=f"σ = {s:g}".replace(".", ","))
    ax.set_title(r"Lognormal(0, $\sigma$)", fontsize=9)
    ax = axs[1, 2]
    xp = np.linspace(1, 5, 400)
    for i, a in enumerate([0.5, 1, 2, 4]):
        ax.plot(xp, stats.pareto.pdf(xp, a), color=CATEG[i],
                label=f"α = {a:g}".replace(".", ","))
    ax.set_title(r"Pareto($\alpha$; $x_m = 1$)", fontsize=9)
    for ax in axs.flat:
        ax.legend(fontsize=6)
        virg(ax)
        ax.tick_params(labelsize=7)
    fig.tight_layout()
    salvar(fig, CAP, "galeria_continuas")


def beta_ab():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    x = np.linspace(0.07, 0.2, 500)
    ax = axs[0]
    ax.plot(x, stats.beta.pdf(x, 121, 881), color=CATEG[0],
            label="A: Beta(121, 881)")
    ax.plot(x, stats.beta.pdf(x, 146, 856), color=CATEG[1],
            label="B: Beta(146, 856)")
    ax.fill_between(x, stats.beta.pdf(x, 121, 881), alpha=0.15,
                    color=CATEG[0])
    ax.fill_between(x, stats.beta.pdf(x, 146, 856), alpha=0.15,
                    color=CATEG[1])
    ax.set_xlabel("taxa de conversão")
    ax.set_title("posterioris", fontsize=9)
    ax.legend(fontsize=7)
    virg(ax, "x")
    ax = axs[1]
    k = np.arange(0, 61)
    ax.vlines(k - 0.2, 0, stats.betabinom.pmf(k, 200, 146, 856),
              color=CATEG[2], lw=2, label="beta-binomial")
    ax.vlines(k + 0.2, 0, stats.binom.pmf(k, 200, 0.145),
              color=CATEG[4], lw=2, label="binomial, p = 0,145")
    ax.set_xlim(10, 50)
    ax.set_xlabel("conversões entre 200 novos visitantes")
    ax.set_title("preditiva", fontsize=9)
    ax.legend(fontsize=7)
    virg(ax, "y")
    fig.tight_layout()
    salvar(fig, CAP, "beta_ab")


def normal_limite():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    ax = axs[0]
    z = np.linspace(-4, 4, 400)
    for i, n in enumerate([5, 20, 100]):
        p = 0.2
        k = np.arange(0, n + 1)
        m, s = n * p, np.sqrt(n * p * (1 - p))
        ax.plot((k - m) / s, stats.binom.pmf(k, n, p) * s, "o",
                ms=2.8, color=CATEG[i + 1], label=f"n = {n}")
    ax.plot(z, stats.norm.pdf(z), color=CATEG[0], label="N(0, 1)")
    ax.set_xlim(-4, 4)
    ax.set_title("Bin(n; 0,2) padronizada", fontsize=9)
    ax.legend(fontsize=7)
    ax = axs[1]
    x = np.linspace(0, 8, 400)
    ax.semilogy(x, 2 * stats.norm.sf(x), color=CATEG[0],
                label="N(0, 1)")
    for i, nu in enumerate([1, 4, 30]):
        ax.semilogy(x, 2 * stats.t.sf(x, nu), color=CATEG[i + 1],
                    label=f"t({nu})"
                    + (" = Cauchy" if nu == 1 else ""))
    ax.set_ylim(1e-8, 1.5)
    ax.set_xlabel("x")
    ax.set_title(r"$P(|T| > x)$ em escala log", fontsize=9)
    ax.legend(fontsize=7)
    virg(axs[0])
    fig.tight_layout()
    salvar(fig, CAP, "normal_limite")


def caudas():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.7))
    x = np.linspace(0.01, 30, 600)
    xl = np.logspace(-0.5, 3, 400)
    mods = [("normal |N(0, 3)|", lambda v: 2 * stats.norm.sf(v, 0,
                                                             3)),
            ("Exp(1/3)", lambda v: np.exp(-v / 3)),
            ("lognormal(1, 1)", lambda v: stats.lognorm.sf(v, 1,
                                                        scale=np.e)),
            ("Pareto(1,5; 1)", lambda v: np.minimum(1, v**-1.5)),
            ("|Cauchy|", lambda v: 2 * stats.cauchy.sf(v))]
    for i, (nome, S) in enumerate(mods):
        axs[0].semilogy(x, S(x), color=CATEG[i], label=nome)
        axs[1].loglog(xl, S(xl), color=CATEG[i], label=nome)
    axs[0].set_ylim(1e-10, 1.5)
    axs[0].set_title("P(X > x): eixo y log", fontsize=9)
    axs[0].set_xlabel("x")
    axs[1].set_ylim(1e-8, 1.5)
    axs[1].set_title("P(X > x): log-log", fontsize=9)
    axs[1].set_xlabel("x")
    axs[0].legend(fontsize=6.5, loc="lower left")
    fig.tight_layout()
    salvar(fig, CAP, "caudas")


def seguro():
    rng = np.random.default_rng(3)
    n = 20000
    mu, sig, a = np.log(5), 1.2, 1.5
    xm = 5 / 2**(1 / a)
    ln = np.exp(mu + sig * rng.standard_normal(n))
    pa = xm * rng.random(n)**(-1 / a)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    ax = axs[0]
    i = np.arange(1, n + 1)
    ax.plot(i, np.cumsum(ln) / i, color=CATEG[0], label="lognormal")
    ax.plot(i, np.cumsum(pa) / i, color=CATEG[1], label="Pareto(1,5)")
    ax.axhline(np.exp(mu + sig**2 / 2), color=CATEG[0], ls=":", lw=1)
    ax.axhline(a * xm / (a - 1), color=CATEG[1], ls=":", lw=1)
    ax.set_xscale("log")
    ax.set_xlabel("número de sinistros")
    ax.set_title("média acumulada (R$ mil)", fontsize=9)
    ax.legend(fontsize=7)
    ax = axs[1]
    us = np.linspace(1, 150, 120)
    for x, cor, nome in [(ln, CATEG[0], "lognormal"),
                         (pa, CATEG[1], "Pareto(1,5)")]:
        me = [(x[x > u] - u).mean() if np.sum(x > u) > 10 else np.nan
              for u in us]
        ax.plot(us, me, color=cor, label=nome)
    ax.plot(us, 2 * us, ls="--", color=CATEG[1], lw=0.9,
            label="teoria Pareto: 2u")
    ax.set_xlabel("limiar u (R$ mil)")
    ax.set_title("excesso médio e(u)", fontsize=9)
    ax.legend(fontsize=7)
    fig.tight_layout()
    salvar(fig, CAP, "seguro")


def superdispersao():
    obs = np.array([447, 132, 42, 21, 3, 2])
    k = np.arange(6)
    n = obs.sum()
    m = (k * obs).sum() / n
    v = ((k - m)**2 * obs).sum() / (n - 1)
    p = m / v
    r = m * p / (1 - p)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    ax = axs[0]
    ax.bar(k, obs, color=CATEG[0], alpha=0.75, width=0.7,
           label="observado")
    ax.plot(k, n * stats.poisson.pmf(k, m), "s-", color=CATEG[1],
            ms=4,
            lw=1.1, label="Poisson")
    ax.plot(k, n * stats.nbinom.pmf(k, r, p), "o-", color=CATEG[2],
            ms=4,
            lw=1.1, label="binomial negativa")
    ax.set_yscale("log")
    ax.set_xlabel("acidentes por operária")
    ax.set_ylabel("frequência (log)")
    ax.legend(fontsize=7)
    ax = axs[1]
    lam = np.linspace(0.001, 2.5, 400)
    ax.plot(lam, stats.gamma.pdf(lam, r, scale=(1 - p) / p),
            color=CATEG[2])
    ax.fill_between(lam, stats.gamma.pdf(lam, r, scale=(1 - p) / p),
                    color=CATEG[2], alpha=0.2)
    ax.axvline(m, color=CATEG[1], ls="--", lw=1)
    ax.text(m + 0.05, 3, "Poisson: todas\ncom λ = 0,47", fontsize=7,
            color=CATEG[1])
    ax.set_ylim(0, 4)
    ax.set_xlabel("propensão individual λ")
    ax.set_title("mistura: λ ~ Gama", fontsize=9)
    virg(ax)
    fig.tight_layout()
    salvar(fig, CAP, "superdispersao")


def zipf_cidades():
    pop = np.array([11452, 6211, 2817, 2429, 2418, 2316, 2064, 1774,
                    1489, 1437, 1333, 1303, 1292, 1139, 1038, 958,
                    898,
                    897, 866, 834])
    rk = np.arange(1, 21)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    ax = axs[0]
    ax.loglog(pop, rk, "o", color=CATEG[0], ms=4)
    b = np.polyfit(np.log(pop), np.log(rk), 1)
    xx = np.linspace(800, 12000, 50)
    ax.loglog(xx, np.exp(b[1]) * xx**b[0], "--", color=CATEG[1],
              label=f"inclinação {b[0]:.2f}".replace(".", ","))
    for nome, i in [("São Paulo", 0), ("Rio", 1), ("Salvador", 4)]:
        ax.annotate(nome, (pop[i], rk[i]), fontsize=7,
                    xytext=(4, 3), textcoords="offset points")
    ax.set_xlabel("população (mil)")
    ax.set_ylabel("posto")
    ax.legend(fontsize=7)
    ax = axs[1]
    u = np.linspace(0, 1, 200)
    ax.plot(u, u, color="#999999", lw=0.8)
    for i, a in enumerate([1.16, 1.5, 2.5]):
        ax.plot(u, 1 - (1 - u)**(1 - 1 / a), color=CATEG[i],
                label=f"α = {a:g}".replace(".", ","))
    ax.plot([0.8], [1 - 0.2**(1 - 1 / 1.16)], "o", color=CATEG[0],
            ms=4)
    ax.set_xlabel("fração da população (do menor ao maior)")
    ax.set_title("curva de Lorenz da Pareto", fontsize=9)
    ax.legend(fontsize=7)
    virg(ax)
    fig.tight_layout()
    salvar(fig, CAP, "zipf_cidades")


def captura_recaptura():
    N = np.arange(110, 701)
    L = stats.hypergeom.pmf(12, N, 60, 50)
    fig, ax = plt.subplots(figsize=(6.2, 2.4))
    ax.plot(N, L, color=CATEG[0])
    ok = (stats.hypergeom.cdf(12, N, 60, 50) >= 0.025) & \
        (stats.hypergeom.sf(11, N, 60, 50) >= 0.025)
    ax.fill_between(N, L, where=ok, color=CATEG[0], alpha=0.2,
                    label="faixa plausível (167 a 441)")
    ax.axvline(250, color=CATEG[1], ls="--", lw=1,
               label="Lincoln–Petersen: 250")
    ax.set_xlabel("tamanho da população N")
    ax.set_ylabel("P(K = 12 | N)")
    ax.legend(fontsize=7)
    virg(ax, "y")
    fig.tight_layout()
    salvar(fig, CAP, "captura_recaptura")


def mills():
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    x = np.linspace(0.3, 6, 400)
    phi = stats.norm.pdf(x)
    ax = axs[0]
    ax.semilogy(x, stats.norm.sf(x), color="k", lw=1.8,
                label="P(Z > x)")
    ax.semilogy(x, phi / x, "--", color=CATEG[1],
                label="superior φ(x)/x")
    ax.semilogy(x, x / (1 + x**2) * phi, ":", color=CATEG[0],
                lw=2, label="inferior xφ(x)/(1+x²)")
    ax.semilogy(x, np.exp(-x**2 / 2), "-.", color=CATEG[2],
                label="Chernoff exp(−x²/2)")
    ax.set_ylim(1e-10, 2)
    ax.set_xlabel("x")
    ax.set_title("cauda da normal e cotas", fontsize=9)
    ax.legend(fontsize=6.5)
    virg(ax, "x")
    ax = axs[1]
    n = np.logspace(1, 8, 200)
    med = stats.norm.isf(-np.expm1(np.log(0.5) / n))
    ax.semilogx(n, med, color=CATEG[0], label="mediana do máximo")
    ax.semilogx(n, np.sqrt(2 * np.log(n)), "--", color=CATEG[1],
                label="√(2 log n)")
    ax.set_xlabel("n (número de normais)")
    ax.set_title("máximo de n normais independentes", fontsize=9)
    ax.legend(fontsize=7)
    virg(ax, "y")
    fig.tight_layout()
    salvar(fig, CAP, "mills")


def thompson():
    from comum.gerador import Gerador
    p = np.array([0.10, 0.12, 0.15])
    K, T = 3, 3000
    g = Gerador(2027)
    a, b = np.ones(K), np.ones(K)
    frac = np.zeros((T, K))
    reg = np.zeros(T)
    cont = np.zeros(K)
    r = 0.0
    for t in range(T):
        u = g.unif(K + 1)
        j = int(np.argmax(stats.beta.ppf(u[:K], a, b)))
        y = int(u[K] < p[j])
        a[j] += y
        b[j] += 1 - y
        cont[j] += 1
        r += p.max() - p[j]
        frac[t] = cont / (t + 1)
        reg[t] = r
    tt = np.arange(1, T + 1)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6))
    ax = axs[0]
    for i in range(K):
        rot = f"versão {i + 1}: p = {p[i]:g}".replace(".", ",")
        ax.plot(tt, frac[:, i], color=CATEG[i], label=rot)
    ax.set_xlabel("visitante t")
    ax.set_ylabel("fração das exibições")
    ax.legend(fontsize=7)
    virg(ax, "y")
    ax = axs[1]
    ax.plot(tt, reg, color=CATEG[0], label="Thompson")
    ax.plot(tt, tt * (p.max() - p.mean()), "--", color=CATEG[1],
            label="divisão igual (teste A/B/C)")
    ax.set_xlabel("visitante t")
    ax.set_ylabel("arrependimento acumulado")
    ax.legend(fontsize=7)
    fig.tight_layout()
    salvar(fig, CAP, "thompson")


def temperatura():
    p = np.array([0.50, 0.20, 0.15, 0.10, 0.05])
    z = np.log(p)

    def sm(T):
        a = z / T
        e = np.exp(a - a.max())
        return e / e.sum()

    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.6),
                                 width_ratios=[1.1, 1])
    k = np.arange(1, 6)
    for j, (T, cor) in enumerate([(0.5, CATEG[1]), (1.0, CATEG[0]),
                                  (2.0, CATEG[2])]):
        a1.bar(k + (j - 1) * 0.26, sm(T), width=0.26, color=cor,
               label=f"$\\tau={T:g}$".replace(".", "{,}"))
    a1.set_xticks(k)
    a1.set_xlabel("símbolo (por posto)")
    a1.set_ylabel("probabilidade")
    a1.legend(fontsize=8)
    virg(a1, "y")
    Ts = np.logspace(-2, 2, 300)
    H = []
    for T in Ts:
        q = sm(T)
        q = q[q > 0]
        H.append(-np.sum(q * np.log(q)))
    a2.plot(Ts, H, color=CATEG[0])
    a2.axhline(np.log(5), color=COR["cinza"], ls=":", lw=0.9)
    a2.text(0.012, np.log(5) - 0.17, "$\\ln 5$", fontsize=8,
            color=COR["cinza"])
    a2.set_xscale("log")
    a2.set_xlabel("temperatura $\\tau$")
    a2.set_ylabel("entropia (nats)")
    virg(a2, "y")
    salvar(fig, CAP, "temperatura")


if __name__ == "__main__":
    bernoulli_filhas()
    poisson_binomial()
    dados_classicos()
    gols_bahia()
    falta_memoria()
    soma_exponenciais()
    pronto_socorro()
    galeria_continuas()
    beta_ab()
    normal_limite()
    caudas()
    seguro()
    superdispersao()
    zipf_cidades()
    captura_recaptura()
    mills()
    thompson()
    temperatura()
