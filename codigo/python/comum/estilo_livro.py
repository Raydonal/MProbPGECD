"""Estilo gráfico comum às figuras do livro (paleta, fontes e salvamento)."""
from pathlib import Path

import matplotlib as mpl
import matplotlib.pyplot as plt

RAIZ = Path(__file__).resolve().parents[2]          # pasta codigo/
DADOS = RAIZ / "dados"
FIGURAS = RAIZ / "figuras"

# Paleta do livro: Okabe-Ito (2008), segura para daltonismo.
# No LaTeX, os tons usados em texto são escurecidos (contraste).
COR = {
    "primaria":   "#0072B2",
    "secundaria": "#009E73",
    "destaque":   "#D55E00",
    "ouro":       "#E69F00",
    "violeta":    "#CC79A7",
    "cinza":      "#5C6770",
    "fundo":      "#F4F7FB",
}
# Paleta categórica para séries, nesta ordem fixa. Separação mínima
# simulada (Machado 2009) >= 16 nos três tipos de daltonismo.
# Laranja e azul-celeste: pouco contraste no branco, rotule direto.
CATEG = ["#0072B2", "#D55E00", "#009E73",
         "#E69F00", "#CC79A7", "#56B4E9"]
CICLO = CATEG


def aplicar_estilo():
    """Configura o matplotlib com o estilo do livro."""
    mpl.rcParams.update({
        "figure.dpi": 150,
        "savefig.bbox": "tight",
        "font.family": "sans-serif",
        "font.sans-serif": ["Lato", "DejaVu Sans"],
        "mathtext.fontset": "dejavuserif",
        "font.size": 9,
        "axes.titlesize": 10,
        "axes.labelsize": 9,
        "axes.edgecolor": COR["cinza"],
        "axes.labelcolor": "#222222",
        "axes.spines.top": False,
        "axes.spines.right": False,
        "axes.grid": True,
        "grid.color": "#DDE3EA",
        "grid.linewidth": 0.6,
        "axes.prop_cycle": mpl.cycler(color=CICLO),
        "xtick.color": COR["cinza"],
        "ytick.color": COR["cinza"],
        "legend.frameon": False,
        "lines.linewidth": 1.6,
    })


def salvar(fig, capitulo, nome):
    """Salva a figura em figuras/capXX/nome.pdf (formato vetorial para o LaTeX)."""
    destino = FIGURAS / capitulo
    destino.mkdir(parents=True, exist_ok=True)
    caminho = destino / f"{nome}.pdf"
    fig.savefig(caminho)
    plt.close(fig)
    print(f"figura salva: {caminho.relative_to(RAIZ)}")
    return caminho
