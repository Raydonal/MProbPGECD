-- Cap. 15: Estudo de caso: Chebyshev a partir de Markov.
import Mathlib

open MeasureTheory ProbabilityTheory

set_option linter.unusedSectionVars false

namespace Cap15.Chebyshev

variable {Ω : Type*} [MeasurableSpace Ω]
variable (P : Measure Ω) [IsProbabilityMeasure P]

/-! ## Tentativa 1: usar o lema pronto da Mathlib.
O lema existe, mas fala de P (em [0, ∞]), não de P.real. -/
/--
error: Type mismatch
  meas_ge_le_variance_div_sq hX hc
has type
  P {ω | c ≤ |X ω - ∫ (x : Ω), X x ∂P|} ≤ ENNReal.ofReal (Var[X; P] / c ^ 2)
but is expected to have type
  P.real {ω | c ≤ |X ω - ∫ (x : Ω), X x ∂P|} ≤ Var[X; P] / c ^ 2
-/
#guard_msgs in
example (X : Ω → ℝ) (hX : MemLp X 2 P) {c : ℝ} (hc : 0 < c) :
    P.real {ω | c ≤ |X ω - P[X]|} ≤ Var[X; P] / c ^ 2 := by
  exact meas_ge_le_variance_div_sq hX hc

/-! ## Tentativa 2: o lema dos eventos, esquecendo c > 0. -/
/--
error: unsolved goals
Ω : Type u_1
inst✝¹ : MeasurableSpace Ω
P : Measure Ω
inst✝ : IsProbabilityMeasure P
X : Ω → ℝ
c : ℝ
ω : Ω
⊢ c ≤ |X ω| ↔ |c| ≤ |X ω|
-/
#guard_msgs in
example (X : Ω → ℝ) (c : ℝ) :
    {ω | c ≤ |X ω|} = {ω | c ^ 2 ≤ X ω ^ 2} := by
  ext ω
  change c ≤ |X ω| ↔ c ^ 2 ≤ X ω ^ 2
  rw [sq_le_sq]

/-! ## O lema dos eventos, com a hipótese que faltava. -/
theorem evento_quadrado (X : Ω → ℝ) {c : ℝ} (hc : 0 < c) :
    {ω | c ≤ |X ω|} = {ω | c ^ 2 ≤ X ω ^ 2} := by
  ext ω
  change c ≤ |X ω| ↔ c ^ 2 ≤ X ω ^ 2
  rw [sq_le_sq, abs_of_pos hc]

/-! ## A prova completa. -/
theorem chebyshev_de_markov (X : Ω → ℝ) (hX : MemLp X 2 P)
    {c : ℝ} (hc : 0 < c) :
    P.real {ω | c ≤ |X ω - P[X]|} ≤ Var[X; P] / c ^ 2 := by
  -- Passo 1: Y = (X - E X)² é não negativa e integrável.
  set m := P[X]
  set Y : Ω → ℝ := fun ω ↦ (X ω - m) ^ 2
  have hY0 : 0 ≤ Y := fun ω ↦ sq_nonneg _
  have hYint : Integrable Y P :=
    (hX.sub (memLp_const m)).integrable_sq
  -- Passo 2: Markov para Y no nível c².
  have hM := mul_meas_ge_le_integral_of_nonneg
    (Filter.Eventually.of_forall hY0) hYint (c ^ 2)
  -- Passo 3: reescrever o evento e a integral.
  rw [← evento_quadrado (fun ω ↦ X ω - m) hc] at hM
  rw [← variance_eq_integral hX.aemeasurable] at hM
  -- Passo 4: dividir por c² > 0.
  rw [le_div_iff₀ (by positivity)]
  linarith

-- Quais axiomas a prova usa? Só os três padrões da Mathlib.
/--
info: 'Cap15.Chebyshev.chebyshev_de_markov' depends on axioms: [propext, Classical.choice, Quot.sound]
-/
#guard_msgs in
#print axioms chebyshev_de_markov

end Cap15.Chebyshev
