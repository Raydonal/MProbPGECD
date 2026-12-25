-- Cap. 15: Problemas resolvidos ao vivo na Aula 15.
import Mathlib

open MeasureTheory

set_option linter.unusedSectionVars false

namespace Cap15.Aula

/-! ## Problema 1: transitividade da implicação. -/
theorem trans_imp (p q r : Prop) :
    (p → q) → (q → r) → (p → r) := by
  intro hpq hqr hp
  exact hqr (hpq hp)

/-! ## Problema 2: quadrado de ímpar é ímpar. -/
theorem impar_quadrado (n : ℤ) (h : Odd n) : Odd (n ^ 2) := by
  obtain ⟨k, hk⟩ := h            -- n = 2k + 1
  use 2 * k ^ 2 + 2 * k          -- n² = 2(2k²+2k) + 1
  rw [hk]
  ring

/-! ## Problema 3: soma geométrica, sem subtração em ℕ. -/
theorem geometrica (n : ℕ) :
    (∑ i ∈ Finset.range n, 2 ^ i) + 1 = 2 ^ n := by
  induction n with
  | zero => simp
  | succ k hi =>
    rw [Finset.sum_range_succ, pow_succ]
    omega

section Prob

variable {Ω : Type*} [MeasurableSpace Ω]
variable (P : Measure Ω) [IsProbabilityMeasure P]

/-! ## Problema 4: P(A \ B) ≥ P A - P B. -/
theorem diferenca (A B : Set Ω) :
    P.real A - P.real B ≤ P.real (A \ B) := by
  have h1 : P.real A ≤ P.real (A \ B) + P.real B := by
    calc P.real A ≤ P.real ((A \ B) ∪ B) :=
          measureReal_mono (by
            rw [Set.sdiff_union_self]  -- (A \ B) ∪ B = A ∪ B
            exact Set.subset_union_left)
      _ ≤ P.real (A \ B) + P.real B :=
          measureReal_union_le _ _
  linarith

/-! ## Problema 5: Boole para três eventos. -/
theorem boole_tres (A B C : Set Ω) :
    P (A ∪ B ∪ C) ≤ P A + P B + P C := by
  calc P (A ∪ B ∪ C) ≤ P (A ∪ B) + P C :=
        measure_union_le _ _
    _ ≤ P A + P B + P C := by
        gcongr
        exact measure_union_le _ _

/-! ## Problema 6: Markov no dobro da média. -/
theorem markov_dobro (X : Ω → ℝ) (h0 : 0 ≤ X)
    (hX : Integrable X P) (hE : 0 < ∫ ω, X ω ∂P) :
    P.real {ω | 2 * (∫ ω, X ω ∂P) ≤ X ω} ≤ 1 / 2 := by
  have hM := mul_meas_ge_le_integral_of_nonneg
    (Filter.Eventually.of_forall h0) hX (2 * ∫ ω, X ω ∂P)
  nlinarith

end Prob

/-! ## Problema 7: verdadeiro ou falso? (n - 1) + 1 = n em ℕ. -/
theorem falso_em_N : ¬ ∀ n : ℕ, n - 1 + 1 = n := by
  intro h
  have h0 := h 0            -- 0 - 1 + 1 = 0, isto é, 1 = 0
  omega

end Cap15.Aula
