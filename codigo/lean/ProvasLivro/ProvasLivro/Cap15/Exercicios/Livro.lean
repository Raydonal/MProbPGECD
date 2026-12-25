-- Cap. 15: Exercícios propostos do livro (enunciados em Lean).
import Mathlib

open MeasureTheory ProbabilityTheory

set_option linter.unusedSectionVars false

namespace Cap15.Exercicios

/-! ## Exercício: contrapositiva na lógica pura. -/
theorem contrapositiva (p q : Prop) (h : p → q) : ¬q → ¬p := by
  sorry

/-! ## Exercício: ímpar + ímpar é par. -/
theorem impar_mais_impar (m n : ℤ) (hm : Odd m) (hn : Odd n) :
    Even (m + n) := by
  sorry

/-! ## Exercício: soma dos n primeiros ímpares. -/
theorem soma_impares (n : ℕ) :
    ∑ i ∈ Finset.range n, (2 * i + 1) = n ^ 2 := by
  sorry

/-! ## Exercício: limite do dobro (ε/2). -/
theorem limite_dobro (a : ℕ → ℝ) (L : ℝ)
    (h : ∀ ε > 0, ∃ N, ∀ n ≥ N, |a n - L| < ε) :
    ∀ ε > 0, ∃ N, ∀ n ≥ N, |2 * a n - 2 * L| < ε := by
  sorry

/-! ## Exercício: distributividade e imagem inversa. -/
theorem distributiva {Ω : Type*} (A B C : Set Ω) :
    A ∩ (B ∪ C) = (A ∩ B) ∪ (A ∩ C) := by
  sorry

theorem preimagem_inter {Ω E : Type*} (X : Ω → E)
    (B C : Set E) : X ⁻¹' (B ∩ C) = X ⁻¹' B ∩ X ⁻¹' C := by
  sorry

section Prob

variable {Ω : Type*} [MeasurableSpace Ω]
variable (P : Measure Ω) [IsProbabilityMeasure P]

/-! ## Exercício: desigualdade de Bonferroni. -/
theorem bonferroni (A B : Set Ω) (hB : MeasurableSet B) :
    P.real A + P.real B - 1 ≤ P.real (A ∩ B) := by
  sorry

/-! ## Exercício: independência passa ao complementar. -/
theorem indep_compl (A B : Set Ω) (hB : MeasurableSet B)
    (h : P.real (A ∩ B) = P.real A * P.real B) :
    P.real (A ∩ Bᶜ) = P.real A * P.real Bᶜ := by
  sorry

/-! ## Exercício: cota da união para uma classe finita. -/
theorem cota_uniao {H : Type*} (C : Finset H) (A : H → Set Ω)
    (δ : ENNReal) (h : ∀ i ∈ C, P (A i) ≤ δ) :
    P (⋃ i ∈ C, A i) ≤ C.card * δ := by
  sorry

/-! ## Exercício: Markov na forma de quociente. -/
theorem markov_quociente (X : Ω → ℝ) (h0 : 0 ≤ X)
    (hX : Integrable X P) {ε : ℝ} (hε : 0 < ε) :
    P.real {ω | ε ≤ X ω} ≤ (∫ ω, X ω ∂P) / ε := by
  sorry

/-! ## Exercício: Borel–Cantelli com cauda geométrica. -/
theorem borel_cantelli_geometrico (A : ℕ → Set Ω)
    (h : ∀ n, P (A n) ≤ 2⁻¹ ^ n) :
    P (Filter.limsup A Filter.atTop) = 0 := by
  sorry

end Prob

end Cap15.Exercicios
