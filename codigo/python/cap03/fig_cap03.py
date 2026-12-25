"""Figuras do Capítulo 3: condicionamento e independência."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import numpy as np  # noqa: E402
import matplotlib.pyplot as plt  # noqa: E402
from matplotlib.ticker import FuncFormatter, MaxNLocator  # noqa: E402
from comum.estilo_livro import (  # noqa: E402
    COR, CATEG, aplicar_estilo, salvar)
from comum.gerador import Gerador  # noqa: E402

aplicar_estilo()
VIRG = FuncFormatter(lambda x, _: f"{x:g}".replace(".", ","))
PCT = FuncFormatter(lambda x, _: f"{100 * x:g}%".replace(".", ","))


def virgula(ax, x=True, y=True):
    if x:
        ax.xaxis.set_major_formatter(VIRG)
    if y:
        ax.yaxis.set_major_formatter(VIRG)


def frequencia_condicional():
    """N(A e B)/N(B) estabiliza em P(A|B) = 1/3 (dois dados)."""
    fig, ax = plt.subplots(figsize=(6.2, 2.4))
    for j in range(4):
        if j == 0:
            u = Gerador(2027).unif(2 * 60000)
        else:
            u = np.random.default_rng(10 + j).random(2 * 60000)
        d = np.floor(6 * u).reshape(-1, 2) + 1
        A = (d == 6).any(axis=1)
        B = d[:, 0] != d[:, 1]
        nB = np.cumsum(B)
        nAB = np.cumsum(A & B)
        n = np.arange(1, len(B) + 1)
        ok = nB > 0
        ax.plot(n[ok], nAB[ok] / nB[ok], lw=1.0, color=CATEG[j],
                alpha=0.9 if j == 0 else 0.6)
    ax.axhline(1 / 3, color=COR["cinza"], ls="--", lw=1)
    ax.text(1.3e4, 1 / 3 + 0.03, r"$P(A\mid B)=1/3$",
            color=COR["cinza"])
    ax.set_xscale("log")
    ax.set_ylim(0, 0.7)
    ax.set_xlabel("número de lançamentos $n$")
    ax.set_ylabel(r"$N_n(A\cap B)/N_n(B)$")
    virgula(ax, x=False)
    salvar(fig, "cap03", "frequencia_condicional")


def vpp_prevalencia():
    """Valor preditivo positivo × prevalência e atualização de
    chances."""
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.7))
    pi = np.logspace(-4, np.log10(0.6), 400)
    testes = [("antígeno (80%, 99%)", 0.80, 0.99, CATEG[0]),
              ("RT-PCR (95%, 99,8%)", 0.95, 0.998, CATEG[1])]
    for nome, se, es, c in testes:
        vpp = se * pi / (se * pi + (1 - es) * (1 - pi))
        a1.plot(pi, vpp, color=c, label=nome)
    for p0 in (0.001, 0.01, 0.1):
        v = 0.8 * p0 / (0.8 * p0 + 0.01 * (1 - p0))
        a1.plot(p0, v, "o", color=CATEG[0], ms=4)
        a1.annotate(f"{100 * v:.0f}%", (p0, v),
                    textcoords="offset points",
                    xytext=(5, -10), fontsize=7, color=CATEG[0])
    a1.set_xscale("log")
    a1.set_xlabel("prevalência (probabilidade pré-teste)")
    a1.set_ylabel("VPP = P(doente | +)")
    a1.xaxis.set_major_formatter(PCT)
    a1.yaxis.set_major_formatter(PCT)
    a1.legend(fontsize=7, loc="lower right")
    a1.set_title("(a) o mesmo teste, contextos diferentes",
                 fontsize=8)
    # (b) probabilidade a posteriori em função da a priori
    p0 = np.linspace(0.0005, 0.9995, 500)
    o0 = p0 / (1 - p0)
    for k, lab, c in [(80, "após 1 positivo", CATEG[0]),
                      (80 ** 2, "após 2 positivos", CATEG[2]),
                      (0.2 / 0.99, "após 1 negativo", CATEG[1])]:
        o = o0 * k
        a2.plot(p0, o / (1 + o), color=c, label=lab)
    a2.plot([0, 1], [0, 1], color=COR["cinza"], ls=":", lw=1)
    a2.set_xlabel("probabilidade a priori")
    a2.set_ylabel("probabilidade a posteriori")
    virgula(a2)
    a2.legend(fontsize=7, loc="lower right")
    a2.set_title("(b) chance a posteriori = RV × chance a priori",
                 fontsize=8)
    fig.tight_layout()
    salvar(fig, "cap03", "vpp_prevalencia")


def simpson_calculo_renal():
    """Diagrama de Baker-Kramer para os dados de cálculo renal."""
    fig, ax = plt.subplots(figsize=(6.2, 2.9))
    trat = [("A: cirurgia aberta", 81 / 87, 192 / 263, 87 / 350,
             CATEG[0]),
            ("B: percutânea", 234 / 270, 55 / 80, 270 / 350,
             CATEG[1])]
    x = np.linspace(0, 1, 2)
    for nome, tp, tg, f, c in trat:
        ax.plot(x, tg + (tp - tg) * x, color=c, lw=1.6, label=nome)
        tot = tg + (tp - tg) * f
        ax.plot(f, tot, "o", color=c, ms=7, zorder=5)
        ax.annotate(f"global {100 * tot:.0f}%".replace(".", ","),
                    (f, tot), textcoords="offset points",
                    xytext=(-10, 10) if c == CATEG[1] else (-8, 9),
                    color=c, fontsize=8)
        ax.plot([0, 1], [tg, tp], "s", color=c, ms=4)
    ax.text(1.03, 0.93, "pequenos", fontsize=7, color=COR["cinza"],
            va="center")
    ax.text(-0.01, 0.75, "grandes", fontsize=7, color=COR["cinza"],
            ha="right", va="center")
    ax.set_xlim(-0.12, 1.14)
    ax.set_ylim(0.64, 0.97)
    ax.set_xlabel("fração de pacientes com cálculo pequeno")
    ax.set_ylabel("taxa de sucesso")
    ax.yaxis.set_major_formatter(PCT)
    ax.xaxis.set_major_formatter(PCT)
    ax.legend(fontsize=8, loc="upper left")
    salvar(fig, "cap03", "simpson_calculo_renal")


def spam_contribuicoes():
    """Contribuições de cada palavra à log-chance de spam
    (naive Bayes)."""
    palavras = ["grátis", "promoção", "clique", "urgente",
                "reunião", "relatório"]
    c_s = np.array([240, 160, 200, 120, 8, 4])
    c_h = np.array([12, 30, 24, 60, 180, 150])
    p_s = (c_s + 1) / 402
    p_h = (c_h + 1) / 602
    x = np.array([1, 1, 0, 0, 1, 0])
    contrib = np.where(x == 1, np.log(p_s / p_h),
                       np.log((1 - p_s) / (1 - p_h)))
    rot = ["a priori (400:600)"] + [
        f"{w} ({'presente' if xi else 'ausente'})"
        for w, xi in zip(palavras, x)]
    val = np.concatenate([[np.log(400 / 600)], contrib])
    fim = np.cumsum(val)
    ini = fim - val
    fig, ax = plt.subplots(figsize=(6.2, 2.8))
    y = np.arange(len(val))[::-1]
    for yi, a, b, v in zip(y, ini, fim, val):
        ax.barh(yi, b - a, left=a,
                color=CATEG[1] if v > 0 else CATEG[0], height=0.6)
        ax.text(max(a, b) + 0.1, yi, f"{v:+.2f}".replace(".", ","),
                va="center", fontsize=7)
    ax.axvline(0, color=COR["cinza"], lw=0.8)
    ax.set_yticks(y)
    ax.set_yticklabels(rot, fontsize=7)
    ax.set_xlabel("log-chance acumulada de spam")
    ax.set_title("'promoção: reunião grátis'  ->  log-chance final "
                 f"{fim[-1]:.2f}, P(spam) = "
                 f"{1 / (1 + np.exp(-fim[-1])):.2f}"
                 .replace(".", ","),
                 fontsize=8)
    ax.grid(axis="y", visible=False)
    salvar(fig, "cap03", "spam_contribuicoes")


def confiabilidade_curvas():
    """Confiabilidade de n componentes em série e em paralelo."""
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.5),
                                 sharey=True)
    p = np.linspace(0, 1, 300)
    for j, n in enumerate((1, 2, 5, 10)):
        a1.plot(p, p ** n, color=CATEG[j], label=f"n = {n}")
        a2.plot(p, 1 - (1 - p) ** n, color=CATEG[j], label=f"n = {n}")
    a1.set_title("(a) série: $p^n$", fontsize=8)
    a2.set_title("(b) paralelo: $1-(1-p)^n$", fontsize=8)
    for a in (a1, a2):
        a.set_xlabel("confiabilidade do componente $p$")
        virgula(a)
    a1.set_ylabel("confiabilidade do sistema")
    a1.legend(fontsize=7)
    fig.tight_layout()
    salvar(fig, "cap03", "confiabilidade_curvas")


def borel_cantelli():
    """Contagem de ocorrências de eventos independentes A_n."""
    fig, ax = plt.subplots(figsize=(6.2, 2.6))
    rng = np.random.default_rng(3)
    n = np.arange(1, 10 ** 5 + 1)
    for j in range(6):
        a = rng.random(n.size) < 1 / n
        ax.step(n, np.cumsum(a), where="post", color=CATEG[0], lw=0.9,
                alpha=0.8, label=r"$P(A_n)=1/n$" if j == 0 else None)
        b = rng.random(n.size) < 1 / n ** 2
        ax.step(n, np.cumsum(b), where="post", color=CATEG[1], lw=0.9,
                alpha=0.8,
                label=r"$P(A_n)=1/n^2$" if j == 0 else None)
    ax.plot(n, np.log(n) + 0.5772, color=COR["cinza"], ls="--", lw=1,
            label=r"$\sum_{k\leq n} 1/k \approx \ln n + 0{,}58$")
    ax.set_xscale("log")
    ax.set_xlabel("$n$")
    ax.set_ylabel("ocorrências até $n$")
    ax.yaxis.set_major_locator(MaxNLocator(integer=True))
    ax.legend(fontsize=7, loc="upper left")
    salvar(fig, "cap03", "borel_cantelli")


def corridas_maximas():
    """Maior corrida de caras em n lançamentos versus log2 n."""
    fig, ax = plt.subplots(figsize=(6.2, 2.6))
    rng = np.random.default_rng(7)
    kmax = 17
    n = 2 ** kmax
    ks = np.arange(1, kmax + 1)
    todas = []
    for r in range(40):
        x = rng.random(n) < 0.5
        # comprimento da corrida que termina em cada posição
        idx = np.arange(n)
        ult_zero = np.maximum.accumulate(np.where(~x, idx, -1))
        corr = idx - ult_zero
        mx = np.maximum.accumulate(corr)
        v = mx[2 ** ks - 1]
        todas.append(v)
        ax.plot(2 ** ks, v, color=CATEG[0], alpha=0.15, lw=0.8)
    ax.plot(2 ** ks, np.mean(todas, axis=0), color=CATEG[0], lw=1.8,
            label="média de 40 sequências")
    ax.plot(2 ** ks, ks, color=CATEG[1], ls="--", lw=1.4,
            label=r"$\log_2 n$")
    ax.set_xscale("log", base=2)
    ax.set_xlabel("número de lançamentos $n$")
    ax.set_ylabel("maior corrida de caras")
    ax.legend(fontsize=7, loc="upper left")
    salvar(fig, "cap03", "corridas_maximas")


def polya_beta():
    """Urna de Pólya: trajetórias e distribuição limite Beta(2, 1)."""
    fig, (a1, a2) = plt.subplots(
        1, 2, figsize=(6.2, 2.6),
        gridspec_kw={"width_ratios": [1.4, 1]})
    rng = np.random.default_rng(2027)
    n = 1000
    for j in range(20):
        r, b = 2, 1
        fr = np.empty(n)
        for t in range(n):
            if rng.random() < r / (r + b):
                r += 1
            else:
                b += 1
            fr[t] = r / (r + b)
        a1.plot(np.arange(1, n + 1), fr, lw=0.8,
                color=CATEG[j % 5], alpha=0.85)
    # urna comum (com reposição simples) para comparação
    s = np.cumsum(rng.random(n) < 2 / 3)
    a1.plot(np.arange(1, n + 1), (2 + s) / (3 + np.arange(1, n + 1)),
            color="black", lw=1.4, ls="--", label="urna sem reforço")
    a1.set_xscale("log")
    a1.set_xlabel("retirada $n$")
    a1.set_ylabel("fração de vermelhas")
    a1.legend(fontsize=7, loc="lower left")
    a1.set_title("(a) cada urna converge a um limite próprio",
                 fontsize=8)
    virgula(a1, x=False)
    M = 5000
    r = np.full(M, 2.0)
    b = np.full(M, 1.0)
    for t in range(n):
        v = rng.random(M) < r / (r + b)
        r += v
        b += ~v
    a2.hist(r / (r + b), bins=25, density=True, color=CATEG[2],
            alpha=0.6, edgecolor="white")
    xx = np.linspace(0, 1, 100)
    a2.plot(xx, 2 * xx, color=CATEG[1], lw=1.6, label="Beta(2, 1)")
    a2.set_xlabel("fração após 1000 retiradas")
    a2.set_ylabel("densidade")
    a2.legend(fontsize=7, loc="upper left")
    a2.set_title("(b) o limite é aleatório", fontsize=8)
    virgula(a2)
    fig.tight_layout()
    salvar(fig, "cap03", "polya_beta")


def ruina_jogador():
    """Probabilidade de atingir N e trajetórias do capital."""
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(6.2, 2.6))
    N = 100
    i = np.arange(0, N + 1)
    for j, (p, lab) in enumerate([(0.5, "p = 0,5"),
                                  (18 / 37, "p = 18/37 (roleta)"),
                                  (0.47, "p = 0,47"),
                                  (0.45, "p = 0,45")]):
        if p == 0.5:
            pv = i / N
        else:
            rho = (1 - p) / p
            pv = (1 - rho ** i) / (1 - rho ** N)
        a1.plot(i, pv, color=CATEG[j], label=lab)
    a1.set_xlabel("capital inicial $i$ (meta $N = 100$)")
    a1.set_ylabel("P(atingir $N$ antes de 0)")
    a1.legend(fontsize=7, loc="upper left")
    virgula(a1, x=False)
    rng = np.random.default_rng(11)
    p = 18 / 37
    for k in range(12):
        x = [10]
        while 0 < x[-1] < 20:
            x.append(x[-1] + (1 if rng.random() < p else -1))
        c = CATEG[2] if x[-1] == 20 else CATEG[1]
        a2.plot(x, color=c, lw=0.9, alpha=0.85)
    a2.axhline(20, color=COR["cinza"], ls=":", lw=1)
    a2.axhline(0, color=COR["cinza"], ls=":", lw=1)
    a2.set_xlabel("rodada")
    a2.set_ylabel("capital")
    a2.set_title("12 noites na roleta: $i = 10$, $N = 20$",
                 fontsize=8)
    fig.tight_layout()
    salvar(fig, "cap03", "ruina_jogador")


if __name__ == "__main__":
    frequencia_condicional()
    vpp_prevalencia()
    simpson_calculo_renal()
    spam_contribuicoes()
    confiabilidade_curvas()
    borel_cantelli()
    corridas_maximas()
    polya_beta()
    ruina_jogador()
