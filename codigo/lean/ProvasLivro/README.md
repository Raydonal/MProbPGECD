# ProvasLivro: o código Lean do livro *Probabilidade: intuição, rigor e aplicações*

Este projeto reúne todas as provas formais do Capítulo 15 ("Provas formais com Lean")
do livro do curso PPGECD000000001 (PGECD/UFBA). Tudo o que aparece impresso no livro,
nos slides da Aula 15, na Lista 15 e nas soluções foi copiado destes arquivos e é
verificado pelo Lean 4 com a biblioteca Mathlib.

## Estrutura

| Caminho | Conteúdo |
|---|---|
| `ProvasLivro/Cap15/01_primeiros_passos.lean` | tipos, proposições, primeiras táticas |
| `ProvasLivro/Cap15/02_tecnicas.lean` | as técnicas do Cap. 0: direta, contrapositiva, contradição, casos, indução, ε-N, existência e unicidade |
| `ProvasLivro/Cap15/03_conjuntos.lean` | conjuntos, imagem inversa, σ-álgebras, mensurabilidade |
| `ProvasLivro/Cap15/04_probabilidade.lean` | complementar, Boole, condicional, Bayes, independência, Markov, Chebyshev, Borel–Cantelli, lei forte |
| `ProvasLivro/Cap15/05_boole_finita.lean` | desigualdade de Boole finita por indução |
| `ProvasLivro/Cap15/06_chebyshev.lean` | estudo de caso: Chebyshev a partir de Markov, com tentativas que falham |
| `ProvasLivro/Cap15/07_riscos.lean` | axiomas falsos, hipóteses contraditórias, convenções (`2 - 3 = 0` em ℕ, `1 / 0 = 0`) |
| `ProvasLivro/Cap15/08_aula.lean` | problemas resolvidos na Aula 15 |
| `ProvasLivro/Cap15/Exercicios/` | enunciados com `sorry`, para o aluno (exercícios do livro e Lista 15) |
| `ProvasLivro/Cap15/Solucoes/` | soluções completas, sem `sorry` (cópia do professor; não vai para o repositório público) |

Os arquivos de `Exercicios/` não entram em `ProvasLivro.lean`, porque contêm `sorry` de
propósito; os de `Solucoes/` também não, porque não são distribuídos. Compile-os um a um com
`lake env lean`. O arquivo `07_riscos.lean` declara um axioma falso (`trapaca`) para mostrar como
o comando `#print axioms` o denuncia.

## Instalação

1. Instale o `elan`, o gerenciador de versões do Lean:
   ```bash
   curl https://raw.githubusercontent.com/leanprover/elan/master/elan-init.sh -sSf | sh
   ```
   (no Windows, siga as instruções em <https://lean-lang.org/install/>). Opcionalmente, instale
   o VS Code com a extensão "Lean 4", que mostra o estado da prova enquanto você escreve.
2. Entre nesta pasta e baixe a Mathlib já compilada (cerca de 5 GB):
   ```bash
   cd codigo/lean/ProvasLivro
   lake exe cache get
   ```
   A versão do Lean fica fixada em `lean-toolchain`; o `elan` a instala sozinho.

## Como compilar

```bash
lake build ProvasLivro                                    # tudo o que está registrado
lake env lean ProvasLivro/Cap15/02_tecnicas.lean          # um arquivo
lake env lean ProvasLivro/Cap15/Exercicios/Lista.lean     # só avisos de sorry
```

Uma compilação sem erros significa que o núcleo do Lean conferiu cada prova. Os avisos de
estilo da Mathlib (cabeçalho de direitos autorais, `module`) podem ser ignorados.

Para resolver um exercício, abra o arquivo em `Exercicios/`, troque cada `sorry` por uma
prova e compile até desaparecerem os avisos. Não rode `lake update`: isso trocaria a versão
da Mathlib e obrigaria a recompilar tudo.
