"""Cap. 1: Figuras de dados e simulação do capítulo.

Saída em figuras/cap01/.
"""
import sys
from math import comb, exp, factorial, log1p
from pathlib import Path

import matplotlib.pyplot as plt
import numpy as np
from matplotlib.ticker import FuncFormatter

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from comum.estilo_livro import (  # noqa: E402
    CATEG, COR, aplicar_estilo, salvar)

aplicar_estilo()
CAP = "cap01"
LARG = 5.3                       # largura do texto (polegadas)


def virgula(casas=1):
    """Formatador de eixo com vírgula decimal."""
    return FuncFormatter(
        lambda v, _: f"{v:.{casas}f}".replace(".", ","))


# ------------------------------------------------------------------
# 1. Regularidade estatística: frequência relativa de caras
# ------------------------------------------------------------------
def fig_frequencia_relativa():
    rng = np.random.default_rng(2027)
    n = np.arange(1, 10001)
    fig, ax = plt.subplots(figsize=(LARG, 2.5))
    banda = 1.96 * 0.5 / np.sqrt(n)
    ax.fill_between(n, 0.5 - banda, 0.5 + banda, color=COR["fundo"],
                    edgecolor="#C9D3DF", lw=0.6)
    for i in range(5):
        x = rng.random(n.size) < 0.5
        ax.plot(n, np.cumsum(x) / n, color=CATEG[i], lw=1.0,
                alpha=0.9)
    ax.axhline(0.5, color=COR["cinza"], lw=0.8, ls="--")
    ax.set_xscale("log")
    ax.set_ylim(0, 1)
    ax.set_xlim(1, 1e4)
    ax.set_xlabel("número de lançamentos $n$ (escala log)")
    ax.set_ylabel(r"$r_n(\mathrm{cara})$")
    ax.yaxis.set_major_formatter(virgula(2))
    ax.text(12, 0.08,
            r"faixa $\frac{1}{2} \pm \frac{1{,}96}{2\sqrt{n}}$",
            fontsize=8, color=COR["cinza"])
    salvar(fig, CAP, "frequencia_relativa")


# ------------------------------------------------------------------
# 2. De Méré: um seis em n lances × duplo seis em n lances
# ------------------------------------------------------------------
def fig_de_mere():
    fig, eixos = plt.subplots(1, 2, figsize=(LARG, 2.3))
    n1 = np.arange(1, 13)
    p1 = 1 - (5 / 6) ** n1
    n2 = np.arange(1, 49)
    p2 = 1 - (35 / 36) ** n2
    for ax, n, p, m, tit in [
            (eixos[0], n1, p1, 4,
             "ao menos um 6 em $n$ lances de um dado"),
            (eixos[1], n2, p2, 24,
             "ao menos um duplo 6 em $n$ lances")]:
        cores = [CATEG[1] if k == m else CATEG[0] for k in n]
        ax.bar(n, p, color=cores, width=0.75, lw=0)
        ax.axhline(0.5, color=COR["cinza"], lw=0.8, ls="--")
        ax.set_title(tit, fontsize=8.5)
        ax.set_xlabel("$n$")
        ax.yaxis.set_major_formatter(virgula(1))
        ax.set_ylim(0, 1)
        k = m - 1
        ax.annotate(f"$n={m}$: {p[k]:.4f}".replace(".", ","),
                    xy=(m, p[k]), xytext=(m * 0.25 + 0.3, 0.85),
                    fontsize=8, color="#222",
                    arrowprops=dict(arrowstyle="-",
                                    color=COR["cinza"], lw=0.6))
    eixos[0].set_ylabel("probabilidade")
    fig.tight_layout()
    salvar(fig, CAP, "de_mere")


# ------------------------------------------------------------------
# 3. Ocupação: MB, BE e FD
# ------------------------------------------------------------------
def p_cela(j, n, k, est):
    if est == "MB":
        return comb(n, j) * (k - 1) ** (n - j) / k ** n
    if est == "BE":
        return comb(n - j + k - 2, n - j) / comb(n + k - 1, n)
    return {0: 1 - n / k, 1: n / k}.get(j, 0.0)


def fig_ocupacao():
    n, k = 10, 20
    j = np.arange(0, 6)
    fig, ax = plt.subplots(figsize=(LARG, 2.3))
    nomes = {"MB": "Maxwell–Boltzmann", "BE": "Bose–Einstein",
             "FD": "Fermi–Dirac"}
    for i, est in enumerate(["MB", "BE", "FD"]):
        p = [p_cela(int(x), n, k, est) for x in j]
        ax.bar(j + (i - 1) * 0.26, p, width=0.24, color=CATEG[i],
               label=nomes[est], lw=0)
    ax.set_xticks(j)
    ax.set_xlabel("número de partículas no estado 1")
    ax.set_ylabel("probabilidade")
    ax.yaxis.set_major_formatter(virgula(1))
    ax.legend(fontsize=8)
    ax.set_title(f"{n} partículas em {k} estados", fontsize=9)
    salvar(fig, CAP, "ocupacao")


# ------------------------------------------------------------------
# 4. Desarranjos: convergência para 1/e e número de pontos fixos
# ------------------------------------------------------------------
def fig_desarranjos():
    D = [1, 0]
    for n in range(2, 13):
        D.append((n - 1) * (D[n - 1] + D[n - 2]))
    n = np.arange(1, 13)
    p = np.array([1 - D[m] / factorial(m) for m in n])
    fig, eixos = plt.subplots(1, 2, figsize=(LARG, 2.4))
    ax = eixos[0]
    ax.plot(n, p, "o-", color=CATEG[0], ms=4)
    ax.axhline(1 - exp(-1), color=CATEG[1], lw=0.9, ls="--")
    ax.text(5, 0.74, r"$1-1/e\approx 0{,}632$", color="#222",
            fontsize=8)
    ax.set_xticks([1, 3, 5, 7, 9, 11])
    ax.set_xlabel("número de pessoas $n$")
    ax.set_ylabel("P(alguém tira a si mesmo)")
    ax.yaxis.set_major_formatter(virgula(2))
    ax.set_ylim(0, 1.05)
    ax = eixos[1]
    rng = np.random.default_rng(1)
    R, m = 100000, 20
    perm = np.argsort(rng.random((R, m)), axis=1)
    fix = (perm == np.arange(m)).sum(axis=1)
    k = np.arange(0, 7)
    freq = np.array([(fix == x).mean() for x in k])
    poi = np.array([exp(-1) / factorial(x) for x in k])
    ax.bar(k - 0.18, freq, width=0.36, color=CATEG[0], lw=0,
           label="simulação ($n=20$)")
    ax.bar(k + 0.18, poi, width=0.36, color=CATEG[2], lw=0,
           label=r"$e^{-1}/k!$")
    ax.set_xlabel("número de pontos fixos $k$")
    ax.set_ylabel("frequência")
    ax.yaxis.set_major_formatter(virgula(1))
    ax.legend(fontsize=7.5)
    fig.tight_layout()
    salvar(fig, CAP, "desarranjos")


# ------------------------------------------------------------------
# 5. Aniversários
# ------------------------------------------------------------------
def fig_aniversarios():
    n = np.arange(1, 81)
    exata = np.array([1 - exp(sum(log1p(-i / 365) for i in range(m)))
                      for m in n])
    aprox = 1 - np.exp(-n * (n - 1) / 730)
    meu = 1 - (364 / 365) ** (n - 1)
    fig, eixos = plt.subplots(1, 2, figsize=(LARG, 2.4))
    ax = eixos[0]
    ax.plot(n, exata, color=CATEG[0], label="exata")
    ax.plot(n, aprox, color=CATEG[1], ls="--", lw=1.2,
            label=r"$1-e^{-n(n-1)/730}$")
    for m in (23, 57):
        ax.plot([m, m], [0, exata[m - 1]], color=COR["cinza"], lw=0.6)
        ax.plot(m, exata[m - 1], "o", color=CATEG[0], ms=4)
        ax.text(m + 2, exata[m - 1] - (0.12 if m == 23 else 0.32),
                f"$n={m}$\n{exata[m - 1]:.3f}".replace(".", ","),
                fontsize=7.5)
    ax.set_xlabel("tamanho do grupo $n$")
    ax.set_ylabel("P(ao menos uma coincidência)")
    ax.yaxis.set_major_formatter(virgula(1))
    ax.legend(fontsize=7.5, loc="lower right")
    ax = eixos[1]
    n2 = np.arange(1, 801)
    ax.plot(n2, 1 - (364 / 365) ** (n2 - 1), color=CATEG[2])
    ax.axhline(0.5, color=COR["cinza"], lw=0.8, ls="--")
    m = int(np.argmax(1 - (364 / 365) ** (n2 - 1) >= 0.5)) + 1
    ax.plot(m, 1 - (364 / 365) ** (m - 1), "o", color=CATEG[2], ms=4)
    ax.text(m + 25, 0.42, f"$n={m}$", fontsize=8)
    ax.set_xlabel("tamanho do grupo $n$ (incluindo você)")
    ax.set_ylabel("P(alguém faz anos com você)")
    ax.yaxis.set_major_formatter(virgula(1))
    del meu
    fig.tight_layout()
    salvar(fig, CAP, "aniversarios")


# ------------------------------------------------------------------
# 6. Monty Hall: frequência acumulada de vitórias
# ------------------------------------------------------------------
def fig_monty_hall():
    rng = np.random.default_rng(7)
    R = 3000
    n = np.arange(1, R + 1)
    fig, ax = plt.subplots(figsize=(LARG, 2.3))
    for rep in range(4):
        carro = rng.integers(0, 3, R)
        esc = rng.integers(0, 3, R)
        a = 1.0 if rep == 0 else 0.35
        ax.plot(n, np.cumsum(esc != carro) / n, color=CATEG[0],
                lw=1.0, alpha=a)
        ax.plot(n, np.cumsum(esc == carro) / n, color=CATEG[1],
                lw=1.0, alpha=a)
    ax.axhline(2 / 3, color=CATEG[0], lw=0.7, ls="--")
    ax.axhline(1 / 3, color=CATEG[1], lw=0.7, ls="--")
    ax.text(1100, 0.72, "estratégia: trocar (2/3)", fontsize=8,
            color="#222")
    ax.text(1100, 0.22, "estratégia: ficar (1/3)", fontsize=8,
            color="#222")
    ax.set_xscale("log")
    ax.set_xlim(1, R)
    ax.set_ylim(0, 1)
    ax.set_xlabel("número de jogos (escala log)")
    ax.set_ylabel("frequência de vitórias")
    ax.yaxis.set_major_formatter(virgula(1))
    salvar(fig, CAP, "monty_hall")


# ------------------------------------------------------------------
# 7. Bertrand: três maneiras de sortear uma corda
# ------------------------------------------------------------------
def fig_bertrand():
    rng = np.random.default_rng(3)
    m = 140
    fig, eixos = plt.subplots(1, 3, figsize=(LARG, 2.1))
    tt = np.linspace(0, 2 * np.pi, 300)
    lado = np.sqrt(3)
    titulos = ["A: extremos uniformes", "B: raio e ponto no raio",
               "C: ponto médio no disco"]
    probs = ["1/3", "1/2", "1/4"]
    for i, ax in enumerate(eixos):
        if i == 0:
            t = 2 * np.pi * rng.random((m, 2))
            p1 = np.c_[np.cos(t[:, 0]), np.sin(t[:, 0])]
            p2 = np.c_[np.cos(t[:, 1]), np.sin(t[:, 1])]
        else:
            if i == 1:
                d = rng.random(m)
            else:
                d = np.sqrt(rng.random(m))
            fi = 2 * np.pi * rng.random(m)
            h = np.sqrt(1 - d ** 2)
            c = np.c_[d * np.cos(fi), d * np.sin(fi)]
            v = np.c_[-np.sin(fi), np.cos(fi)]
            p1, p2 = c - h[:, None] * v, c + h[:, None] * v
        comp = np.linalg.norm(p1 - p2, axis=1)
        for a, b, L in zip(p1, p2, comp):
            cor = CATEG[1] if L > lado else CATEG[0]
            ax.plot([a[0], b[0]], [a[1], b[1]], color=cor, lw=0.45,
                    alpha=0.75)
        ax.plot(np.cos(tt), np.sin(tt), color="#222", lw=0.8)
        ax.set_aspect("equal")
        ax.axis("off")
        ax.set_title(titulos[i], fontsize=8)
        ax.text(0, -1.28, f"P(longa) = {probs[i]}", ha="center",
                fontsize=8)
    salvar(fig, CAP, "bertrand")


# ------------------------------------------------------------------
# 8. Monte Carlo: erro ~ 1/sqrt(n) (aniversários, n = 23)
# ------------------------------------------------------------------
def fig_monte_carlo():
    rng = np.random.default_rng(11)
    p = 1 - exp(sum(log1p(-i / 365) for i in range(23)))
    N = 20000
    ns = np.unique(np.logspace(1, np.log10(N), 40).astype(int))
    fig, eixos = plt.subplots(1, 2, figsize=(LARG, 2.4))
    ax = eixos[0]
    erros = []
    for rep in range(30):
        dias = rng.integers(0, 365, (N, 23))
        dias.sort(axis=1)
        col = (np.diff(dias, axis=1) == 0).any(axis=1)
        est = np.cumsum(col) / np.arange(1, N + 1)
        erros.append(est[ns - 1] - p)
        if rep < 8:
            ax.plot(ns, est[ns - 1], color=CATEG[0], lw=0.8,
                    alpha=0.6)
    se = np.sqrt(p * (1 - p) / ns)
    ax.plot(ns, p + 2 * se, color=CATEG[1], lw=1, ls="--")
    ax.plot(ns, p - 2 * se, color=CATEG[1], lw=1, ls="--")
    ax.axhline(p, color="#222", lw=0.7)
    ax.set_xscale("log")
    ax.set_ylim(0.2, 0.8)
    ax.set_xlabel("número de réplicas $n$")
    ax.set_ylabel(r"estimativa $\hat p_n$")
    ax.yaxis.set_major_formatter(virgula(1))
    ax = eixos[1]
    rmse = np.sqrt(np.mean(np.array(erros) ** 2, axis=0))
    ax.loglog(ns, rmse, "o", color=CATEG[0], ms=3,
              label="30 repetições")
    ax.loglog(ns, se, color=CATEG[1], lw=1.2,
              label=r"$\sqrt{p(1-p)/n}$")
    ax.set_xlabel("número de réplicas $n$")
    ax.set_ylabel("erro quadrático médio (raiz)")
    ax.legend(fontsize=7.5)
    fig.tight_layout()
    salvar(fig, CAP, "monte_carlo")


# ------------------------------------------------------------------
# 9. Mega-Sena
# ------------------------------------------------------------------
def fig_megasena():
    T = comb(60, 6)
    fig, eixos = plt.subplots(1, 2, figsize=(LARG, 2.4))
    ax = eixos[0]
    j = np.arange(7)
    pj = [comb(6, x) * comb(54, 6 - x) / T for x in j]
    ax.bar(j, pj, color=CATEG[0], width=0.7, lw=0)
    ax.set_yscale("log")
    ax.set_xlabel("acertos em uma aposta simples")
    ax.set_ylabel("probabilidade (escala log)")
    for x, v in zip(j[4:], pj[4:]):
        ax.text(x, v * 2, f"1 em {1 / v:,.0f}".replace(",", "."),
                ha="center", va="bottom", rotation=90, fontsize=6.5)
    ax.set_ylim(1e-8, 3)
    ax = eixos[1]
    k = np.arange(6, 21)
    nomes = ["sena", "quina", "quadra"]
    for i, acertos in enumerate([6, 5, 4]):
        p = [comb(m, acertos) * comb(60 - m, 6 - acertos) / T
             for m in k]
        ax.plot(k, p, "o-", color=CATEG[i], ms=3, label=nomes[i])
    ax.set_yscale("log")
    ax.set_xlabel("quantidade de números marcados $k$")
    ax.set_ylabel("probabilidade (escala log)")
    ax.legend(fontsize=7.5)
    fig.tight_layout()
    salvar(fig, CAP, "megasena")


# ------------------------------------------------------------------
# 10. Controle de qualidade: curvas características de operação
# ------------------------------------------------------------------
def fig_controle_qualidade():
    N = 200
    D = np.arange(0, 61)
    fig, ax = plt.subplots(figsize=(LARG, 2.4))
    planos = [(20, 1), (50, 2)]
    for i, (n, c) in enumerate(planos):
        hip = [sum(comb(int(d), x) * comb(N - int(d), n - x)
                   for x in range(c + 1)) / comb(N, n) for d in D]
        bino = [sum(comb(n, x) * (d / N) ** x * (1 - d / N) ** (n - x)
                    for x in range(c + 1)) for d in D]
        ax.plot(D / N, hip, color=CATEG[i], label=f"$n={n}$, $c={c}$")
        ax.plot(D / N, bino, color=CATEG[i], ls=":", lw=1.2)
    ax.plot([], [], color="#888", ls=":", label="aprox. binomial")
    ax.set_xlabel("fração de defeituosos no lote $D/N$")
    ax.set_ylabel("P(aceitar o lote)")
    ax.xaxis.set_major_formatter(virgula(2))
    ax.yaxis.set_major_formatter(virgula(1))
    ax.legend(fontsize=8)
    ax.set_title(f"lote de $N={N}$ itens", fontsize=9)
    salvar(fig, CAP, "controle_qualidade")


# ------------------------------------------------------------------
# 11. Crescimento combinatório: 2^n contra o lema de Sauer-Shelah
# ------------------------------------------------------------------
def fig_crescimento():
    n = np.arange(1, 61)
    fig, ax = plt.subplots(figsize=(LARG, 2.5))
    ax.plot(n, 2.0 ** n, color=COR["cinza"], lw=1.4,
            label="$2^n$ (todas as rotulagens)")
    for i, d in enumerate([1, 3, 5]):
        phi = [sum(comb(int(k), j) for j in range(d + 1)) for k in n]
        ax.plot(n, phi, color=CATEG[i], lw=1.3,
                label=f"$\\Phi_{{{d}}}(n)$, dimensão VC ${d}$")
        cota = (np.e * n / d) ** d
        ax.plot(n[n >= d], cota[n >= d], color=CATEG[i], lw=0.9,
                ls=":")
    ax.set_yscale("log")
    ax.set_xlim(1, 60)
    ax.set_ylim(1, 1e12)
    ax.set_xlabel("número de pontos $n$")
    ax.set_ylabel("número de rotulagens")
    ax.legend(fontsize=7, frameon=False, loc="upper left")
    salvar(fig, CAP, "crescimento")


if __name__ == "__main__":
    fig_frequencia_relativa()
    fig_de_mere()
    fig_ocupacao()
    fig_desarranjos()
    fig_aniversarios()
    fig_monty_hall()
    fig_bertrand()
    fig_monte_carlo()
    fig_megasena()
    fig_controle_qualidade()
    fig_crescimento()
