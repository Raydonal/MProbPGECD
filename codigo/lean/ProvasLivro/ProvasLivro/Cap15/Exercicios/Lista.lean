-- Cap. 15: Questões da Lista 15 (enunciados em Lean).
import Mathlib

open MeasureTheory ProbabilityTheory

set_option linter.unusedSectionVars false

namespace Cap15.ListaExercicios

/-! ## Questão 1: currificação. -/
theorem curry_iff (p q r : Prop) :
    (p ∧ q → r) ↔ (p → q → r) := by
  sorry

/-! ## Questão 2: De Morgan para proposições. -/
theorem de_morgan_prop (p q : Prop) :
    ¬(p ∨ q) ↔ ¬p ∧ ¬q := by
  sorry

/-! ## Questão 3: quadrado de par é par. -/
theorem quadrado_par (n : ℤ) (h : Even n) : Even (n ^ 2) := by
  sorry

/-! ## Questão 4: 2ⁿ ≥ n + 1, por indução. -/
theorem pot_dois (n : ℕ) : n + 1 ≤ 2 ^ n := by
  sorry

/-! ## Questão 5: limite da soma (ε/2). -/
theorem limite_soma (a b : ℕ → ℝ) (L M : ℝ)
    (ha : ∀ ε > 0, ∃ N, ∀ n ≥ N, |a n - L| < ε)
    (hb : ∀ ε > 0, ∃ N, ∀ n ≥ N, |b n - M| < ε) :
    ∀ ε > 0, ∃ N, ∀ n ≥ N,
      |(a n + b n) - (L + M)| < ε := by
  sorry

/-! ## Questão 6: inclusão inverte no complementar. -/
theorem compl_inverte {Ω : Type*} {A B : Set Ω} (h : A ⊆ B) :
    Bᶜ ⊆ Aᶜ := by
  sorry

section Prob

variable {Ω : Type*} [MeasurableSpace Ω]
variable (P : Measure Ω) [IsProbabilityMeasure P]

/-! ## Questão 7: evento quase certo não altera interseções. -/
theorem inter_quase_certo (A B : Set Ω) (hB : MeasurableSet B)
    (hA : P.real A = 1) : P.real (A ∩ B) = P.real B := by
  sorry

/-! ## Questão 8: união de dois eventos nulos é nula. -/
theorem uniao_nula (A B : Set Ω) (hA : P A = 0) (hB : P B = 0) :
    P (A ∪ B) = 0 := by
  sorry

/-! ## Questão 9: união enumerável de nulos é nula. -/
theorem uniao_enumeravel_nula (A : ℕ → Set Ω)
    (h : ∀ n, P (A n) = 0) : P (⋃ n, A n) = 0 := by
  sorry

/-! ## Questão 10: Markov de segunda ordem. -/
theorem markov_quadrado (X : Ω → ℝ)
    (hX2 : Integrable (fun ω ↦ X ω ^ 2) P) {ε : ℝ}
    (hε : 0 < ε) :
    P.real {ω | ε ≤ |X ω|} ≤ (∫ ω, X ω ^ 2 ∂P) / ε ^ 2 := by
  sorry

/-! ## Questão 16: média zero e X ≥ 0 forçam X < ε quase sempre. -/
theorem media_zero (X : Ω → ℝ) (h0 : 0 ≤ X) (hX : Integrable X P)
    (hE : ∫ ω, X ω ∂P = 0) {ε : ℝ} (hε : 0 < ε) :
    P.real {ω | ε ≤ X ω} = 0 := by
  sorry

/-! ## Desafio 1: Bonferroni para n eventos. -/
theorem bonferroni_n (A : ℕ → Set Ω) (hA : ∀ i, MeasurableSet (A i))
    (n : ℕ) :
    1 - ∑ i ∈ Finset.range n, P.real (A i)ᶜ ≤
      P.real (⋂ i ∈ Finset.range n, A i) := by
  sorry

end Prob

/-! ## Questão 15: uma conta finita verificada por decide. -/
-- Dois dados: 6 dos 36 resultados somam 7.
theorem soma_sete :
    (Finset.univ.filter
      (fun p : Fin 6 × Fin 6 ↦ p.1.val + p.2.val + 2 = 7)).card
      = 6 := by
  sorry

end Cap15.ListaExercicios
