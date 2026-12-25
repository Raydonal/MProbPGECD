"""Cap. 2: Figuras do capítulo Espaços de probabilidade."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
import matplotlib.pyplot as plt  # noqa: E402
from matplotlib.patches import Rectangle  # noqa: E402
from matplotlib.ticker import FuncFormatter  # noqa: E402
from comum.estilo_livro import (  # noqa: E402
    COR, CATEG, aplicar_estilo, salvar)

aplicar_estilo()
CAP = "cap02"


def virgula(casas=1):
    """Formatador de eixo com vírgula decimal."""
    return FuncFormatter(
        lambda x, _: f"{x:.{casas}f}".replace(".", ","))


# ------------------------------------------------------------
def fig_buffon():
    rng = np.random.default_rng(1777)
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.7),
                                 width_ratios=[1, 1.35])
    # painel 1: agulhas sobre o assoalho (L = d = 1)
    m = 70
    x = rng.uniform(0, 5, m)
    y = rng.uniform(0.2, 3.8, m)
    th = rng.uniform(0, np.pi, m)
    for k in range(5):
        a1.axhline(k, color=COR["cinza"], lw=0.8)
    for xi, yi, ti in zip(x, y, th):
        dx, dy = 0.5 * np.cos(ti), 0.5 * np.sin(ti)
        cruza = np.floor(yi - dy) != np.floor(yi + dy)
        a1.plot([xi - dx, xi + dx], [yi - dy, yi + dy],
                color=COR["destaque"] if cruza else COR["primaria"],
                lw=1.3 if cruza else 0.9)
    a1.set_xlim(-0.6, 5.6)
    a1.set_ylim(-0.3, 4.3)
    a1.set_aspect("equal")
    a1.set_xticks([])
    a1.set_yticks([])
    a1.grid(False)
    for s in a1.spines.values():
        s.set_visible(False)
    a1.set_title("agulhas que cruzam em destaque", fontsize=8)
    # painel 2: estimativa de pi ao longo de n
    n = 200000
    ns = np.arange(1, n + 1)
    for j in range(4):
        yc = rng.uniform(0, 0.5, n)   # distância centro-reta
        t = rng.uniform(0, np.pi / 2, n)
        cruz = np.cumsum(yc <= 0.5 * np.sin(t))
        with np.errstate(divide="ignore"):
            est = 2 * ns / cruz
        a2.plot(ns[50:], est[50:], color=CATEG[j], lw=0.8)
    a2.axhline(np.pi, color="black", lw=0.8, ls="--")
    a2.text(2.2e5, np.pi, r"$\pi$", va="center", fontsize=9)
    a2.set_xscale("log")
    a2.set_ylim(2.6, 3.8)
    a2.yaxis.set_major_formatter(virgula(1))
    a2.set_xlabel("número de agulhas $n$")
    a2.set_ylabel(r"$\hat\pi_n = 2n/C_n$")
    salvar(fig, CAP, "buffon")


# ------------------------------------------------------------
def fig_continuidade():
    rng = np.random.default_rng(33)
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.5))
    # painel 1: B_n = (0, 1/n] decrescendo para o vazio
    for n in range(1, 11):
        a1.add_patch(Rectangle((0, 11 - n - 0.35), 1 / n, 0.7,
                               color=CATEG[0], alpha=0.25 + 0.06 * n,
                               lw=0))
        a1.text(1 / n + 0.02, 11 - n, f"$B_{{{n}}}$", va="center",
                fontsize=7)
    a1.set_xlim(0, 1.15)
    a1.set_ylim(0.3, 10.7)
    a1.set_yticks([])
    a1.xaxis.set_major_formatter(virgula(1))
    a1.set_title(r"$B_n=(0,1/n]\downarrow\varnothing$, "
                 r"$\lambda(B_n)=1/n\to 0$", fontsize=8)
    a1.grid(False)
    # painel 2: A_n = pelo menos uma cara até n
    n = np.arange(1, 13)
    a2.plot(n, 1 - 0.5 ** n, "-", color=COR["primaria"],
            label=r"$\mathbb{P}(A_n)=1-2^{-n}$")
    moedas = rng.random((400, 12)) < 0.5
    ja = np.cumsum(moedas, axis=1) > 0
    a2.plot(n, ja.mean(axis=0), "o", ms=3.5, color=COR["destaque"],
            label="frequência em 400 sequências")
    a2.axhline(1, color=COR["cinza"], lw=0.7, ls=":")
    a2.set_xlabel("$n$ (lançamentos)")
    a2.set_xticks([1, 3, 5, 7, 9, 11])
    a2.set_ylim(0.45, 1.04)
    a2.yaxis.set_major_formatter(virgula(1))
    a2.legend(fontsize=7, loc="lower right")
    a2.set_title(r"$A_n\uparrow A=\{$alguma cara$\}$, "
                 r"$\mathbb{P}(A_n)\uparrow 1$", fontsize=8)
    salvar(fig, CAP, "continuidade")


# ------------------------------------------------------------
def fig_expansao_binaria():
    rng = np.random.default_rng(2)
    fig, axs = plt.subplots(1, 3, figsize=(6.2, 2.3),
                            gridspec_kw={"width_ratios": [1.2, 1, 1]})
    a1, a2, a3 = axs
    u = 0.6875                        # 0,1011 em binário
    bits = "1011"
    for k in range(1, 5):
        for j in range(2 ** k):
            esq = j / 2 ** k
            dentro = esq <= u < esq + 2 ** -k
            a1.add_patch(Rectangle((esq, -k - 0.3), 2 ** -k, 0.6,
                                   fill=True, lw=0.6,
                                   ec="white",
                                   fc=COR["destaque"] if dentro
                                   else CATEG[0], alpha=0.85 if dentro
                                   else 0.25))
        a1.text(-0.04, -k, f"$b_{k}={bits[k - 1]}$", ha="right",
                va="center", fontsize=7)
    a1.axvline(u, color="black", lw=0.7, ls="--")
    a1.text(u + 0.03, -4.5, r"$u=0{,}1011_2$", ha="left", fontsize=7)
    a1.set_xlim(-0.3, 1.02)
    a1.set_ylim(-4.75, -0.5)
    a1.set_xticks([0, 0.5, 1])
    a1.set_xticklabels(["0", "1/2", "1"])
    a1.set_yticks([])
    a1.grid(False)
    a1.set_title("intervalos diádicos", fontsize=8)
    m, k = 40000, 24
    pesos = 0.5 ** np.arange(1, k + 1)
    for ax, p, cor, tit in [(a2, 0.5, CATEG[2], "moeda honesta"),
                            (a3, 0.7, CATEG[4],
                             "moeda com $p=0{,}7$")]:
        b = rng.random((m, k)) < p
        U = b @ pesos
        ax.hist(U, bins=128, density=True, color=cor, lw=0)
        ax.set_title(tit + r": $\sum_k b_k2^{-k}$", fontsize=8)
        ax.set_xticks([0, 0.5, 1])
        ax.set_xticklabels(["0", "1/2", "1"])
        ax.yaxis.set_major_formatter(virgula(0))
    a2.set_ylim(0, 2)
    salvar(fig, CAP, "expansao_binaria")


# ------------------------------------------------------------
def fig_borel_cantelli():
    rng = np.random.default_rng(1909)
    n = 100000
    k = np.arange(1, n + 1)
    fig, axs = plt.subplots(1, 2, figsize=(6.2, 2.6), sharey=False)
    casos = [(axs[0], 1 / k ** 2, r"$p_k=1/k^2$: $\sum p_k<\infty$"),
             (axs[1], 1 / k, r"$p_k=1/k$: $\sum p_k=\infty$")]
    for ax, p, tit in casos:
        for j in range(12):
            N = np.cumsum(rng.random(n) < p)
            ax.step(k, N, where="post", lw=0.8,
                    color=CATEG[j % 5], alpha=0.75)
        ax.plot(k, np.cumsum(p), "k--", lw=1.0,
                label=r"$\sum_{j\leq n}p_j$")
        ax.set_xscale("log")
        ax.set_title(tit, fontsize=8)
        ax.set_xlabel("$n$")
        ax.legend(fontsize=7, loc="lower right")
    axs[0].set_ylabel(r"$N_n=\#\{k\leq n: A_k$ ocorre$\}$")
    salvar(fig, CAP, "borel_cantelli")


# ------------------------------------------------------------
def racionais(m):
    """Primeiros m racionais distintos de [0,1] na ordem de Cantor."""
    vistos, lista = set(), []
    q = 1
    while len(lista) < m:
        for p in range(0, q + 1):
            from fractions import Fraction
            f = Fraction(p, q)
            if f not in vistos:
                vistos.add(f)
                lista.append(f)
                if len(lista) == m:
                    break
        q += 1
    return [float(f) for f in lista]


def fig_cobertura_racionais():
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.6),
                                 width_ratios=[1.6, 1])
    eps = 0.5
    qs = racionais(14)
    for i, q in enumerate(qs, start=1):
        w = eps * 2.0 ** -i
        a1.plot([q - w / 2, q + w / 2], [i, i], color=COR["destaque"],
                lw=4, solid_capstyle="butt")
        a1.plot(q, i, "o", ms=2.5, color=COR["primaria"])
    a1.invert_yaxis()
    a1.set_xlim(-0.15, 1.15)
    a1.set_xticks([0, 0.5, 1])
    a1.set_xticklabels(["0", "1/2", "1"])
    a1.set_ylabel("índice $k$ do racional $q_k$")
    a1.set_title(r"$q_k$ coberto por $I_k$ de comprimento "
                 r"$\varepsilon 2^{-k}$ ($\varepsilon=1/2$)",
                 fontsize=8)
    # painel 2: comprimento total coberto
    qs = racionais(400)
    x = np.linspace(0, 1, 200001)
    cob = np.zeros_like(x, dtype=bool)
    tot = []
    for i, q in enumerate(qs, start=1):
        w = eps * 2.0 ** -i
        cob |= np.abs(x - q) <= w / 2
        tot.append(cob.mean())
    a2.plot(np.arange(1, len(tot) + 1), tot, color=COR["primaria"])
    a2.axhline(eps, color=COR["destaque"], ls="--", lw=0.9)
    a2.text(400, eps + 0.02, r"$\varepsilon$", ha="right", fontsize=9)
    a2.set_xscale("log")
    a2.set_ylim(0, 0.6)
    a2.yaxis.set_major_formatter(virgula(1))
    a2.set_xlabel("racionais cobertos")
    a2.set_ylabel("comprimento da união")
    salvar(fig, CAP, "cobertura_racionais")


# ------------------------------------------------------------
def fig_encontro():
    rng = np.random.default_rng(15)
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.8))
    m = 600
    x = rng.uniform(0, 60, m)
    y = rng.uniform(0, 60, m)
    enc = np.abs(x - y) <= 15
    a1.fill_between([0, 60], [-15, 45], [15, 75], color=CATEG[2],
                    alpha=0.18, lw=0)
    a1.plot(x[enc], y[enc], "o", ms=1.8, color=CATEG[2])
    a1.plot(x[~enc], y[~enc], "o", ms=1.8, color=COR["cinza"],
            alpha=0.6)
    a1.set_xlim(0, 60)
    a1.set_ylim(0, 60)
    a1.set_aspect("equal")
    a1.set_xticks([0, 15, 30, 45, 60])
    a1.set_yticks([0, 15, 30, 45, 60])
    a1.set_xlabel("chegada de A (min)")
    a1.set_ylabel("chegada de B (min)")
    a1.set_title(r"$|X-Y|\leq 15$", fontsize=8)
    w = np.linspace(0, 60, 200)
    a2.plot(w, 1 - (1 - w / 60) ** 2, color=COR["primaria"],
            label="$1-(1-w/60)^2$")
    for wi in [5, 10, 15, 20, 30, 45]:
        xs = rng.uniform(0, 60, 2000)
        ys = rng.uniform(0, 60, 2000)
        a2.plot(wi, np.mean(np.abs(xs - ys) <= wi), "o", ms=3.5,
                color=COR["destaque"])
    a2.plot([], [], "o", ms=3.5, color=COR["destaque"],
            label="simulação (2000 pares)")
    a2.set_xlabel("tolerância de espera $w$ (min)")
    a2.set_ylabel("P(encontro)")
    a2.yaxis.set_major_formatter(virgula(1))
    a2.legend(fontsize=7, loc="lower right")
    salvar(fig, CAP, "encontro")


# ------------------------------------------------------------
def fig_cantor():
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.2),
                                 width_ratios=[1.7, 1])
    ints = [(0.0, 1.0)]
    for nivel in range(6):
        for a, b in ints:
            a1.add_patch(Rectangle((a, -nivel - 0.25), b - a, 0.5,
                                   color=COR["primaria"], lw=0))
        a1.text(1.03, -nivel, f"$C_{nivel}$", va="center", fontsize=7)
        novos = []
        for a, b in ints:
            t = (b - a) / 3
            novos += [(a, a + t), (b - t, b)]
        ints = novos
    a1.set_xlim(0, 1.12)
    a1.set_ylim(-5.6, 0.6)
    a1.set_yticks([])
    a1.set_xticks([0, 1 / 3, 2 / 3, 1])
    a1.set_xticklabels(["0", "1/3", "2/3", "1"])
    a1.grid(False)
    n = np.arange(0, 16)
    a2.plot(n, (2 / 3) ** n, "o-", ms=3, color=COR["destaque"],
            label=r"$\lambda(C_n)=(2/3)^n$")
    a2.set_xlabel("$n$")
    a2.yaxis.set_major_formatter(virgula(1))
    a2.legend(fontsize=7, loc="upper right")
    a2.set_title("$2^n$ intervalos, comprimento total $\\to 0$",
                 fontsize=8)
    salvar(fig, CAP, "cantor")


# ------------------------------------------------------------
def fig_maldicao():
    from math import gamma, pi
    rng = np.random.default_rng(2027)
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.6))
    d = np.arange(1, 31)
    vol = np.array([pi ** (k / 2) / gamma(k / 2 + 1) / 2 ** k
                    for k in d])
    a1.semilogy(d, vol, "-", color=COR["primaria"], lw=1.2,
                label="bola inscrita (exata)")
    a1.semilogy(d, 1 - 0.9 ** d, "-", color=COR["destaque"], lw=1.2,
                label="casca de espessura 0,05")
    for k in [2, 3, 5, 8, 10, 12]:
        x = rng.random((20000, k))
        fr = (((x - 0.5) ** 2).sum(axis=1) <= 0.25).mean()
        a1.plot(k, fr, "o", ms=3.5, color=COR["primaria"])
    a1.set_xlabel("dimensão $d$")
    a1.set_ylabel("fração do volume do cubo")
    a1.set_ylim(1e-9, 2)
    a1.legend(fontsize=7, loc="lower left")
    a1.set_title("pontos: simulação com 20 000 pontos", fontsize=8)
    for j, k in enumerate([2, 10, 100]):
        x, y = rng.random((5000, k)), rng.random((5000, k))
        r = np.sqrt(((x - y) ** 2).sum(axis=1) / (k / 6))
        a2.hist(r, bins=60, range=(0, 2.2), density=True,
                histtype="step", lw=1.2, color=CATEG[j],
                label=f"$d={k}$")
    a2.set_xlabel(r"distância$\,/\sqrt{d/6}$")
    a2.set_ylabel("densidade")
    a2.xaxis.set_major_formatter(virgula(1))
    a2.legend(fontsize=7, loc="upper left")
    a2.set_title("distância entre dois pontos ao acaso",
                 fontsize=8)
    salvar(fig, CAP, "maldicao")


# ------------------------------------------------------------
def aprendiz(rng, N):
    """Risco do limiar sorteado entre os consistentes, n = 1..N."""
    grade = np.arange(101) / 100
    L, U = -np.inf, np.inf
    risco = np.empty(N)
    for n in range(N):
        x = rng.random()
        if x >= 0.37:
            U = min(U, x)
        else:
            L = max(L, x)
        cons = np.flatnonzero((grade > L) & (grade <= U))
        j = rng.choice(cons)
        risco[n] = abs(j - 37) / 100
    return risco


def fig_consistencia():
    rng = np.random.default_rng(1909)
    N = 300
    n = np.arange(1, N + 1)
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.6))
    for j in range(8):
        a1.step(n, aprendiz(rng, N), where="post", lw=0.8,
                color=CATEG[j % 5], alpha=0.8)
    a1.axhline(0.05, color="k", ls="--", lw=0.9)
    a1.text(N, 0.055, r"$\varepsilon=0{,}05$", ha="right",
            va="bottom", fontsize=7)
    a1.set_xscale("log")
    a1.set_xlabel("$n$")
    a1.set_ylabel(r"risco $R(\hat h_n)$")
    a1.yaxis.set_major_formatter(virgula(2))
    a1.set_title("8 trajetórias do aprendiz", fontsize=8)
    M = 2000
    grave = np.array([aprendiz(rng, 120) > 0.05 for _ in range(M)])
    m = np.arange(1, 121)
    a2.semilogy(m, grave.mean(axis=0) + 1e-9, "o", ms=2,
                color=COR["primaria"], label="frequência simulada")
    a2.semilogy(m, np.minimum(1, 2 * 0.94 ** m), "-",
                color=COR["destaque"], lw=1.2,
                label=r"cota $2\cdot0{,}94^n$")
    a2.set_ylim(1e-4, 1.5)
    a2.set_xlabel("$n$")
    a2.set_ylabel(r"$\mathbb{P}(R(\hat h_n)>\varepsilon)$")
    a2.legend(fontsize=7, loc="lower left")
    a2.set_title("cota somável: Borel-Cantelli", fontsize=8)
    salvar(fig, CAP, "consistencia")


# ------------------------------------------------------------
def fig_parada_texto():
    from comum.gerador import Gerador
    R, H = 2000, 200
    t = np.arange(1, H + 1)
    g = Gerador(2027)
    u = g.unif(R * H).reshape(R, H)
    n = np.unique(np.round(np.logspace(0, 3, 200)).astype(int))
    mods = [("A: $q_t=0{,}1$", np.full(H, 0.1), 0.9 ** n),
            ("B: $q_t=1/(t+1)$", 1 / (t + 1), 1 / (n + 1)),
            ("C: $q_t=1/(t+1)^2$", 1 / (t + 1) ** 2,
             (n + 2) / (2 * (n + 1)))]
    pts = np.array([1, 2, 5, 10, 20, 50, 100, 200])
    fig, ax = plt.subplots(figsize=(6.2, 2.6))
    for k, (nome, q, s) in enumerate(mods):
        para = u < q
        T = np.where(para.any(axis=1), para.argmax(axis=1) + 1, H + 1)
        ax.plot(n, s, color=CATEG[k], label=nome)
        ax.plot(pts, [np.mean(T > m) for m in pts], "o", ms=3.5,
                color=CATEG[k])
    ax.axhline(0.5, color=COR["cinza"], lw=0.8, ls=":")
    ax.set_xscale("log")
    ax.set_xlim(1, 1000)
    ax.set_ylim(0, 1)
    ax.yaxis.set_major_formatter(virgula(1))
    ax.set_xlabel("comprimento $n$")
    ax.set_ylabel("$P(T>n)$")
    ax.legend(loc="upper right", fontsize=8)
    salvar(fig, CAP, "parada_texto")


if __name__ == "__main__":
    fig_buffon()
    fig_continuidade()
    fig_expansao_binaria()
    fig_borel_cantelli()
    fig_cobertura_racionais()
    fig_encontro()
    fig_cantor()
    fig_maldicao()
    fig_consistencia()
    fig_parada_texto()
