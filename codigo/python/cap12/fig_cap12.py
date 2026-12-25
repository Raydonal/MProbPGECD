"""Figuras do Cap. 12: Primeiros passos em processos estocásticos."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import math  # noqa: E402
import numpy as np  # noqa: E402
import matplotlib.pyplot as plt  # noqa: E402
from matplotlib.ticker import FuncFormatter  # noqa: E402
from scipy.special import gammaln  # noqa: E402
from comum.estilo_livro import (  # noqa: E402
    COR, CATEG, aplicar_estilo, salvar)

aplicar_estilo()
CAP = "cap12"
virg = FuncFormatter(lambda v, _: f"{v:g}".replace(".", ","))


def passos(rng, n):
    return rng.choice([-1, 1], size=n)


def fig_trajetorias():
    rng = np.random.default_rng(12)
    n = 400
    fig, ax = plt.subplots(figsize=(6.2, 2.6))
    t = np.arange(n + 1)
    for k in range(5):
        s = np.concatenate([[0], np.cumsum(passos(rng, n))])
        ax.plot(t, s, lw=1.0, color=CATEG[k])
    ax.plot(t, np.sqrt(t), "--", color=COR["cinza"], lw=0.9)
    ax.plot(t, -np.sqrt(t), "--", color=COR["cinza"], lw=0.9)
    ax.plot(t, 2 * np.sqrt(t), ":", color=COR["cinza"], lw=0.9)
    ax.plot(t, -2 * np.sqrt(t), ":", color=COR["cinza"], lw=0.9)
    ax.text(n + 4, np.sqrt(n), r"$\sqrt{n}$", va="center", fontsize=8)
    ax.text(n + 4, 2 * np.sqrt(n), r"$2\sqrt{n}$", va="center",
            fontsize=8)
    ax.set_xlabel("passo $n$")
    ax.set_ylabel("$S_n$")
    ax.set_xlim(0, n + 30)
    salvar(fig, CAP, "passeio_trajetorias")


def fig_reflexao():
    rng = np.random.default_rng(7)
    a, n = 6, 120
    while True:
        s = np.concatenate([[0], np.cumsum(passos(rng, n))])
        hit = np.flatnonzero(s == a)
        if len(hit) and 30 < hit[0] < 70 and s[-1] < a - 4:
            break
    tau = hit[0]
    r = s.copy()
    r[tau:] = 2 * a - s[tau:]
    t = np.arange(n + 1)
    fig, ax = plt.subplots(figsize=(6.2, 2.6))
    ax.axhline(a, color=COR["cinza"], lw=0.8, ls="--")
    ax.axhline(0, color=COR["cinza"], lw=0.6)
    ax.plot(t, s, color=CATEG[0], lw=1.3, label="trajetória original")
    ax.plot(t[tau:], r[tau:], color=CATEG[1], lw=1.3, ls="--",
            label=r"refletida após $\tau_a$")
    ax.plot([tau], [a], "o", color=COR["primaria"], ms=6)
    ax.annotate(r"$\tau_a$", (tau, a), xytext=(tau - 8, a + 4),
                arrowprops=dict(arrowstyle="->", color=COR["cinza"]))
    ax.text(n + 2, a, "$a$", va="center")
    ax.text(n + 2, s[-1], "$b$", va="center", color=CATEG[0])
    ax.text(n + 2, r[-1], "$2a-b$", va="center", color=CATEG[1])
    ax.set_xlim(0, n + 14)
    ax.set_xlabel("passo $n$")
    ax.set_ylabel("$S_n$")
    ax.legend(loc="lower left")
    salvar(fig, CAP, "reflexao")


def fig_arcoseno():
    rng = np.random.default_rng(2027)
    R, n2 = 20000, 1000
    S = np.cumsum(rng.choice([-1, 1], size=(R, n2)), axis=1)
    Sant = np.hstack([np.zeros((R, 1)), S[:, :-1]])
    F = np.mean(Sant + S > 0, axis=1)
    fig, (a1, a2) = plt.subplots(
        1, 2, figsize=(6.2, 2.6),
        gridspec_kw=dict(width_ratios=[1, 1.1]))
    a1.hist(F, bins=25, range=(0, 1), density=True,
            color=CATEG[0], alpha=0.75, edgecolor="white", lw=0.6)
    x = np.linspace(0.004, 0.996, 400)
    a1.plot(x, 1 / (np.pi * np.sqrt(x * (1 - x))), color=CATEG[1],
            lw=1.6)
    a1.text(0.5, 2.4, r"$\frac{1}{\pi\sqrt{x(1-x)}}$", ha="center",
            color=CATEG[1], fontsize=10)
    a1.set_ylim(0, 3.2)
    a1.set_xlabel("fração do tempo com $S>0$")
    a1.set_ylabel("densidade")
    a1.xaxis.set_major_formatter(virg)
    i = int(np.argmin(np.abs(F - 0.93)))
    a2.plot(np.arange(n2 + 1), np.concatenate([[0], S[i]]),
            color=CATEG[0], lw=0.9)
    a2.axhline(0, color=COR["cinza"], lw=0.7)
    a2.set_title(f"um jogo: {100 * F[i]:.0f}% do tempo na frente",
                 fontsize=9)
    a2.set_xlabel("lance")
    a2.set_ylabel("$S_n$")
    fig.tight_layout()
    salvar(fig, CAP, "arcoseno")


def u1(n):
    return np.exp(gammaln(2 * n + 1) - 2 * gammaln(n + 1)
                  - 2 * n * np.log(2))


def p3(n):
    j = np.repeat(np.arange(n + 1), n + 1)
    k = np.tile(np.arange(n + 1), n + 1)
    ok = j + k <= n
    j, k = j[ok], k[ok]
    lm = (gammaln(n + 1) - gammaln(j + 1) - gammaln(k + 1)
          - gammaln(n - j - k + 1) - n * np.log(3))
    return u1(n) * np.sum(np.exp(2 * lm))


def fig_passeio_2d():
    rng = np.random.default_rng(3)
    n = 20000
    d = rng.integers(0, 4, n)
    dx = np.select([d == 0, d == 1], [1, -1], 0)
    dy = np.select([d == 2, d == 3], [1, -1], 0)
    x, y = np.cumsum(dx), np.cumsum(dy)
    fig, (a1, a2) = plt.subplots(
        1, 2, figsize=(6.2, 2.8),
        gridspec_kw=dict(width_ratios=[1, 1.25]))
    a1.plot(x, y, lw=0.35, color=CATEG[0])
    a1.plot([0], [0], "o", color=CATEG[1], ms=5)
    a1.plot([x[-1]], [y[-1]], "s", color=COR["primaria"], ms=4)
    a1.set_aspect("equal")
    a1.set_title(r"passeio em $\mathbb{Z}^2$, 20 000 passos",
                 fontsize=9)
    a1.tick_params(labelsize=7)
    N = 400
    nn = np.arange(1, N + 1)
    c1 = np.cumsum(u1(nn))
    c2 = np.cumsum(u1(nn) ** 2)
    c3 = np.cumsum([p3(m) for m in nn])
    curvas = ((c1, CATEG[0], "$d=1$"), (c2, CATEG[1], "$d=2$"),
              (c3, CATEG[2], "$d=3$"))
    for c, cor, rot in curvas:
        a2.plot(2 * nn, c, color=cor)
        a2.text(2 * N * 1.07, c[-1], rot, va="center", color=cor,
                fontsize=8)
    a2.axhline(0.5164, color=CATEG[2], ls=":", lw=0.9)
    a2.set_xscale("log")
    a2.set_yscale("log")
    a2.set_xlim(2, 2 * N * 1.6)
    a2.set_xlabel("passos $2N$")
    a2.set_ylabel("retornos esperados até $2N$")
    a2.yaxis.set_major_formatter(virg)
    fig.tight_layout()
    salvar(fig, CAP, "passeio_2d")


P_CLIMA = np.array([[0.7, 0.2, 0.1], [0.3, 0.4, 0.3],
                    [0.2, 0.3, 0.5]])
PI_CLIMA = np.array([21, 13, 12]) / 46


def fig_markov_convergencia():
    est = ["sol", "nublado", "chuva"]
    n = 12
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.6))
    for i in range(3):
        mu = np.eye(3)[i]
        traj, tv = [mu], []
        for _ in range(n):
            mu = mu @ P_CLIMA
            traj.append(mu)
        traj = np.array(traj)
        tv = 0.5 * np.abs(traj - PI_CLIMA).sum(axis=1)
        a1.plot(range(n + 1), traj[:, 0], "o-", ms=3,
                color=CATEG[i], lw=1.2, label=f"começa em {est[i]}")
        a2.semilogy(range(n + 1), tv, "o-", ms=3, color=CATEG[i],
                    lw=1.2)
    a1.axhline(PI_CLIMA[0], color=COR["cinza"], ls="--", lw=0.8)
    a1.text(n, PI_CLIMA[0] - 0.06, r"$\pi_{\mathrm{sol}}=21/46$",
            ha="right", va="top", fontsize=8)
    a1.set_xlabel("dia $n$")
    a1.set_ylabel(r"$P(X_n=\mathrm{sol})$")
    a1.yaxis.set_major_formatter(virg)
    a1.legend(fontsize=7, loc="upper right")
    for a in (a1, a2):
        a.set_xticks(range(0, n + 1, 2))
    lam2 = 0.3 + math.sqrt(0.03)
    a2.semilogy(range(n + 1), 0.6 * lam2 ** np.arange(n + 1), ":",
                color=COR["cinza"], lw=1)
    a2.text(6, 0.6 * lam2 ** 6 * 2.2, r"$\propto 0{,}473^n$",
            fontsize=8, color=COR["cinza"])
    a2.set_xlabel("dia $n$")
    a2.set_ylabel(r"$\|\mu_n-\pi\|_{\mathrm{VT}}$")
    fig.tight_layout()
    salvar(fig, CAP, "markov_convergencia")


def fig_pagerank():
    pag = ["A", "B", "C", "D", "E", "F"]
    links = {"A": "BC", "B": "CE", "C": "A", "D": "ACE", "E": "DF",
             "F": ""}
    N, alfa = 6, 0.85
    P = np.zeros((N, N))
    for i, a in enumerate(pag):
        if not links[a]:
            P[i] = 1 / N
        for b in links[a]:
            P[i, pag.index(b)] = 1 / len(links[a])
    G = alfa * P + (1 - alfa) / N
    p = np.full(N, 1 / N)
    for _ in range(200):
        p = p @ G
    pos = {"A": (0, 1), "B": (1.2, 1.5), "C": (1.0, 0.25),
           "D": (2.6, 0.2), "E": (2.6, 1.4), "F": (3.7, 0.8)}
    fig, (a1, a2) = plt.subplots(
        1, 2, figsize=(6.2, 2.7),
        gridspec_kw=dict(width_ratios=[1.4, 1]))
    for a in pag:
        for b in links[a]:
            (x0, y0), (x1, y1) = pos[a], pos[b]
            seta = dict(arrowstyle="-|>", color=COR["cinza"], lw=0.9,
                        shrinkA=14, shrinkB=14,
                        connectionstyle="arc3,rad=0.12")
            a1.annotate("", xy=(x1, y1), xytext=(x0, y0),
                        arrowprops=seta)
    for i, a in enumerate(pag):
        a1.scatter(*pos[a], s=4000 * p[i], color=CATEG[0], zorder=3,
                   edgecolor="white", lw=1.5)
        a1.text(*pos[a], a, ha="center", va="center", color="white",
                fontsize=9, fontweight="bold", zorder=4)
    a1.set_xlim(-0.5, 4.2)
    a1.set_ylim(-0.3, 1.9)
    a1.axis("off")
    a1.set_title("área do nó proporcional ao PageRank", fontsize=9)
    ordem = np.argsort(-p, kind="stable")
    a2.barh(range(N), p[ordem][::-1], color=CATEG[0], height=0.6)
    a2.set_yticks(range(N))
    a2.set_yticklabels([pag[k] for k in ordem][::-1])
    for k, v in enumerate(p[ordem][::-1]):
        a2.text(v + 0.005, k, f"{v:.3f}".replace(".", ","),
                va="center", fontsize=7)
    a2.set_xlim(0, 0.34)
    a2.set_xlabel("PageRank")
    a2.xaxis.set_major_formatter(virg)
    a2.grid(axis="y", visible=False)
    fig.tight_layout()
    salvar(fig, CAP, "pagerank")


X_CAUCHY = [-2.3, -1.6, 2.9, 3.4, 4.0]


def lpost(t):
    t = np.asarray(t, dtype=float)
    s = -t ** 2 / 50
    for xi in X_CAUCHY:
        s = s - np.log1p((xi - t) ** 2)
    return s


def fig_metropolis():
    rng = np.random.default_rng(5)
    n = 20000
    grade = np.linspace(-6, 8, 1400)
    dens = np.exp(lpost(grade))
    dens /= np.trapezoid(dens, grade)
    fig, ax = plt.subplots(2, 2, figsize=(6.2, 4.0),
                           gridspec_kw=dict(width_ratios=[2.2, 1]),
                           sharey="row")
    for r, s in enumerate((0.2, 2.0)):
        th = np.zeros(n)
        at, lp = -2.0, lpost(-2.0)
        z, u = rng.normal(size=n), rng.uniform(size=n)
        for t in range(n):
            pr = at + s * z[t]
            lpr = lpost(pr)
            if np.log(u[t]) < lpr - lp:
                at, lp = pr, lpr
            th[t] = at
        ax[r, 0].plot(th[:5000], lw=0.5, color=CATEG[r])
        ax[r, 0].set_ylabel(r"$\theta_t$")
        tit = f"passo da proposta = {s:g}".replace(".", ",")
        ax[r, 0].set_title(tit, fontsize=9, loc="left")
        ax[r, 1].hist(th[1000:], bins=60, range=(-6, 8),
                      density=True, orientation="horizontal",
                      color=CATEG[r], alpha=0.7)
        ax[r, 1].plot(dens, grade, color=COR["primaria"], lw=1.2)
        ax[r, 1].set_xticks([])
    ax[1, 0].set_xlabel("iteração $t$")
    ax[1, 1].set_xlabel("posteriori")
    fig.tight_layout()
    salvar(fig, CAP, "metropolis")


def fig_poisson_chegadas():
    rng = np.random.default_rng(11)
    lam, T = 2.0, 10
    t = np.cumsum(rng.exponential(1 / lam, 40))
    t = t[t <= T]
    fig, (a1, a2) = plt.subplots(
        1, 2, figsize=(6.2, 2.6),
        gridspec_kw=dict(width_ratios=[1.5, 1]))
    xs = np.concatenate([[0], np.repeat(t, 2), [T]])
    ys = np.concatenate([[0, 0], np.repeat(np.arange(1, len(t)), 2),
                         [len(t), len(t)]])
    a1.plot(xs, ys, color=CATEG[0], lw=1.3)
    a1.plot(t, np.zeros_like(t), "|", color=CATEG[1], ms=9)
    a1.plot([0, T], [0, lam * T], "--", color=COR["cinza"], lw=0.9)
    a1.text(T, lam * T, r"$\lambda t$", ha="right", va="bottom",
            fontsize=8)
    a1.annotate("$T_1$", xy=(t[0] / 2, -0.9), ha="center", fontsize=8)
    a1.annotate("$T_2$", xy=((t[0] + t[1]) / 2, -0.9), ha="center",
                fontsize=8)
    a1.set_ylim(-1.6, None)
    a1.set_xlabel("tempo $t$")
    a1.set_ylabel("$N(t)$")
    w = rng.exponential(1 / lam, 5000)
    a2.hist(w, bins=40, range=(0, 3), density=True, color=CATEG[0],
            alpha=0.7)
    x = np.linspace(0, 3, 200)
    a2.plot(x, lam * np.exp(-lam * x), color=CATEG[1])
    a2.set_xlabel("tempo entre chegadas")
    a2.set_title(r"$\mathrm{Exp}(\lambda=2)$", fontsize=9)
    a2.xaxis.set_major_formatter(virg)
    a2.yaxis.set_major_formatter(virg)
    fig.tight_layout()
    salvar(fig, CAP, "poisson_chegadas")


def lam_cc(t):
    return 20 + 40 * np.sin(np.pi * (t - 8) / 5) ** 2


def fig_poisson_afinamento():
    rng = np.random.default_rng(4)
    fig, (a1, a2) = plt.subplots(
        2, 1, figsize=(6.2, 3.9),
        gridspec_kw=dict(height_ratios=[1.6, 1]))
    cand = 8 + np.cumsum(rng.exponential(1 / 60, 900))
    cand = cand[cand < 18]
    alt = rng.uniform(0, 60, len(cand))
    ok = alt < lam_cc(cand)
    tt = np.linspace(8, 18, 400)
    a1.plot(tt, lam_cc(tt), color=COR["primaria"], lw=1.4)
    a1.axhline(60, color=COR["cinza"], ls="--", lw=0.8)
    a1.scatter(cand[ok], alt[ok], s=5, color=CATEG[0],
               label="aceito (chamada)")
    a1.scatter(cand[~ok], alt[~ok], s=5, color=CATEG[1], marker="x",
               lw=0.6, label="descartado")
    a1.text(18.05, 60, r"$\lambda^*=60$", va="center", fontsize=8)
    a1.text(13, 64, r"$\lambda(t)$", color=COR["primaria"],
            fontsize=9)
    a1.set_ylabel("chamadas/hora")
    a1.set_xlim(8, 19)
    a1.set_ylim(0, 72)
    a1.legend(loc="upper right", fontsize=7, ncol=2,
              bbox_to_anchor=(1, 1.16))
    a1.set_xlabel("hora do dia")
    # superposição
    T = 4
    t1 = np.cumsum(rng.exponential(1 / 2.0, 30))
    t1 = t1[t1 < T]
    t2 = np.cumsum(rng.exponential(1 / 1.0, 30))
    t2 = t2[t2 < T]
    a2.plot(t1, np.full_like(t1, 2), "o", color=CATEG[0], ms=4)
    a2.plot(t2, np.full_like(t2, 1), "s", color=CATEG[2], ms=4)
    a2.plot(t1, np.zeros_like(t1), "o", color=CATEG[0], ms=4)
    a2.plot(t2, np.zeros_like(t2), "s", color=CATEG[2], ms=4)
    for yy in (0, 1, 2):
        a2.axhline(yy, color=COR["cinza"], lw=0.5)
    a2.set_yticks([0, 1, 2])
    a2.set_yticklabels([r"soma: $\lambda_1+\lambda_2=3$",
                        r"mensagens: $\lambda_2=1$",
                        r"telefone: $\lambda_1=2$"], fontsize=7)
    a2.set_ylim(-0.6, 2.6)
    a2.set_xlim(0, T)
    a2.grid(False)
    a2.set_xlabel("tempo (min)")
    fig.tight_layout()
    salvar(fig, CAP, "poisson_afinamento")


def fig_martingal_parado():
    rng = np.random.default_rng(21)
    p = 18 / 37
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.7))
    # passeio parado em -10 ou +10
    for k in range(6):
        s, traj = 0, [0]
        while abs(s) < 10:
            s += rng.choice([-1, 1])
            traj.append(s)
        a1.plot(traj + [s] * (300 - len(traj)) if len(traj) < 300
                else traj[:300], lw=0.9, color=CATEG[k % 5])
    a1.axhline(10, color=COR["cinza"], ls="--", lw=0.8)
    a1.axhline(-10, color=COR["cinza"], ls="--", lw=0.8)
    a1.set_xlim(0, 300)
    a1.set_xlabel("passo $n$")
    a1.set_ylabel(r"$S_{\tau\wedge n}$")
    a1.set_title(r"passeio parado em $\pm 10$", fontsize=9)
    # estratégia de dobrar: 40 noites
    for k in range(40):
        fort, traj = 0, [0]
        while len(traj) < 101:
            perdas = 0
            while perdas < 10 and rng.uniform() >= p:
                perdas += 1
            if perdas == 10:
                fort -= 1023
                traj.append(fort)
                break
            fort += 1
            traj.append(fort)
        cor = CATEG[1] if traj[-1] < 0 else CATEG[0]
        a2.plot(traj, lw=0.8, color=cor, alpha=0.8)
    a2.set_xlabel("ciclos (rodadas até ganhar)")
    a2.set_ylabel("ganho acumulado (fichas)")
    a2.set_title("dobrar a aposta: 40 noites", fontsize=9)
    fig.tight_layout()
    salvar(fig, CAP, "martingal_parado")


def fig_ruina():
    fig, ax = plt.subplots(figsize=(6.2, 2.5))
    N = 100
    i = np.arange(N + 1)
    for p, cor, rot in ((0.5, CATEG[0], "justo, $p=1/2$"),
                        (18 / 37, CATEG[1], "roleta, $p=18/37$"),
                        (0.45, CATEG[2], "$p=0{,}45$")):
        r = (1 - p) / p
        y = i / N if p == 0.5 else (r ** i - 1) / (r ** N - 1)
        ax.plot(i, y, color=cor, label=rot)
    ax.set_xlabel("capital inicial $i$ (meta $N=100$, apostas de 1)")
    ax.set_ylabel("P(atingir a meta)")
    ax.yaxis.set_major_formatter(virg)
    ax.legend()
    salvar(fig, CAP, "ruina")


def fig_donsker():
    rng = np.random.default_rng(8)
    fig, axs = plt.subplots(1, 4, figsize=(6.2, 2.1), sharey=True)
    for ax, n in zip(axs, (10, 100, 1000, 100000)):
        s = np.concatenate([[0], np.cumsum(rng.choice([-1, 1], n))])
        ax.plot(np.arange(n + 1) / n, s / np.sqrt(n),
                lw=0.8 if n > 100 else 1.2, color=CATEG[0])
        tit = f"$n={n}$" if n < 1e5 else "$n=10^5$"
        ax.set_title(tit, fontsize=9)
        ax.set_xticks([0, 1])
        ax.set_xlabel("$t$")
    axs[0].set_ylabel(r"$W_n(t)=S_{nt}/\sqrt{n}$")
    fig.tight_layout()
    salvar(fig, CAP, "donsker")


if __name__ == "__main__":
    fig_trajetorias()
    fig_reflexao()
    fig_arcoseno()
    fig_passeio_2d()
    fig_markov_convergencia()
    fig_pagerank()
    fig_metropolis()
    fig_poisson_chegadas()
    fig_poisson_afinamento()
    fig_martingal_parado()
    fig_ruina()
    fig_donsker()
