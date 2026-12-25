-- Cap. 15: Riscos: axiomas, hipóteses vazias e convenções.
import Mathlib

open MeasureTheory

namespace Cap15.Riscos

/-! ## 1. Um axioma falso prova qualquer coisa. -/
axiom trapaca : False

theorem um_igual_dois : (1 : ℕ) = 2 := trapaca.elim

-- O verificador aceita, mas #print axioms denuncia.
/--
info: 'Cap15.Riscos.um_igual_dois' depends on axioms: [trapaca]
-/
#guard_msgs in
#print axioms um_igual_dois

/-! ## 2. Hipóteses contraditórias: a prova certa do nada.
"Toda probabilidade em que todo evento tem medida 0
satisfaz P A = 1/2." Correto e inútil: não há tal P. -/
theorem vazio {Ω : Type*} [MeasurableSpace Ω]
    (P : Measure Ω) [IsProbabilityMeasure P]
    (h : ∀ A : Set Ω, P A = 0) (A : Set Ω) : P A = 1 / 2 := by
  have h1 : P Set.univ = 1 := measure_univ
  rw [h Set.univ] at h1     -- h1 : 0 = 1
  exact absurd h1 zero_ne_one

/-! ## 3. Convenções que não são as do papel. -/
-- Subtração em ℕ trunca em zero.
example : (2 : ℕ) - 3 = 0 := rfl

-- Divisão por zero vale zero.
example : (1 : ℝ) / 0 = 0 := div_zero 1

-- Por isso "a média de n observações" com n = 0 é 0,
-- e um enunciado sem n > 0 pode ser trivialmente verdadeiro.
example (x : ℕ → ℝ) :
    (∑ i ∈ Finset.range 0, x i) / (0 : ℝ) = 0 := by simp

/-! ## 4. Enunciado errado: Boole com igualdade é falso.
A IA pode "provar" P(A ∪ B) = P A + P B se esquecermos a
hipótese de disjunção? Não: o enunciado é refutável. -/
theorem igualdade_falsa :
    ¬ ∀ (A B : Set Bool),
      (Measure.dirac true) (A ∪ B) =
        Measure.dirac true A + Measure.dirac true B := by
  intro h
  have h1 := h {true} {true}
  simp at h1
  norm_num at h1

end Cap15.Riscos
