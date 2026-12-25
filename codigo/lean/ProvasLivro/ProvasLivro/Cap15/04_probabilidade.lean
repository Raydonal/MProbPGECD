-- Cap. 15: Probabilidade na Mathlib: axiomas e primeiras regras.
import Mathlib

open MeasureTheory ProbabilityTheory
open scoped ENNReal

-- Vários resultados abaixo valem para qualquer medida; o aviso
-- de hipótese não usada fica desligado neste arquivo.
set_option linter.unusedSectionVars false

namespace Cap15.Probabilidade

variable {Ω : Type*} [MeasurableSpace Ω]
variable (P : Measure Ω) [IsProbabilityMeasure P]

/-! ## O espaço de probabilidade: Ω, a σ-álgebra e P. -/
-- P Ω = 1 é um campo da classe IsProbabilityMeasure.
example : P Set.univ = 1 := measure_univ

-- As probabilidades vivem em [0, ∞] (o tipo ℝ≥0∞).
example (A : Set Ω) : P A ≤ 1 := prob_le_one

/-! ## Complementar e monotonia. -/
theorem prob_compl (A : Set Ω) (hA : MeasurableSet A) :
    P Aᶜ = 1 - P A :=
  prob_compl_eq_one_sub hA

theorem monotonia {A B : Set Ω} (h : A ⊆ B) : P A ≤ P B :=
  measure_mono h

/-! ## Desigualdade de Boole (subaditividade). -/
theorem boole_dois (A B : Set Ω) : P (A ∪ B) ≤ P A + P B :=
  measure_union_le A B

theorem boole_enumeravel (A : ℕ → Set Ω) :
    P (⋃ n, A n) ≤ ∑' n, P (A n) :=
  measure_iUnion_le A

/-! ## Inclusão e exclusão, em números reais. -/
-- P.real A é P A convertido para ℝ.
theorem inclusao_exclusao (A B : Set Ω) (hB : MeasurableSet B) :
    P.real (A ∪ B) = P.real A + P.real B - P.real (A ∩ B) := by
  have h := measureReal_union_add_inter (μ := P) (s := A) hB
  linarith

/-! ## Probabilidade condicional e Bayes. -/
-- P[B | A] = P(A)⁻¹ * P(A ∩ B), por definição.
theorem cond_def (A B : Set Ω) (hA : MeasurableSet A) :
    P[B | A] = (P A)⁻¹ * P (A ∩ B) :=
  cond_apply hA P B

theorem regra_produto (A B : Set Ω) (hA : MeasurableSet A) :
    P[B | A] * P A = P (A ∩ B) :=
  cond_mul_eq_inter hA B P

theorem prob_total (A B : Set Ω) (hA : MeasurableSet A) :
    P[B | A] * P A + P[B | Aᶜ] * P Aᶜ = P B :=
  cond_add_cond_compl_eq hA P

theorem bayes (A B : Set Ω) (hA : MeasurableSet A)
    (hB : MeasurableSet B) :
    P[A | B] = (P B)⁻¹ * P[B | A] * P A :=
  cond_eq_inv_mul_cond_mul hB hA P

/-! ## Independência de dois eventos. -/
theorem indep_produto (A B : Set Ω) (hA : MeasurableSet A)
    (hB : MeasurableSet B) :
    IndepSet A B P ↔ P (A ∩ B) = P A * P B :=
  indepSet_iff_measure_inter_eq_mul hA hB P

/-! ## Markov e Chebyshev. -/
-- Markov: ε P(X ≥ ε) ≤ E X, para X ≥ 0 integrável.
theorem markov (X : Ω → ℝ) (h0 : 0 ≤ X) (hX : Integrable X P)
    (ε : ℝ) : ε * P.real {ω | ε ≤ X ω} ≤ ∫ ω, X ω ∂P :=
  mul_meas_ge_le_integral_of_nonneg
    (Filter.Eventually.of_forall h0) hX ε

-- Chebyshev: P(|X - E X| ≥ c) ≤ Var X / c², com X ∈ L².
theorem chebyshev (X : Ω → ℝ) (hX : MemLp X 2 P) {c : ℝ}
    (hc : 0 < c) :
    P {ω | c ≤ |X ω - P[X]|} ≤
      ENNReal.ofReal (variance X P / c ^ 2) :=
  meas_ge_le_variance_div_sq hX hc

/-! ## Borel–Cantelli. -/
-- Primeiro lema: Σ P(Aₙ) < ∞ ⇒ P(Aₙ infinitas vezes) = 0.
theorem borel_cantelli_1 (A : ℕ → Set Ω)
    (h : ∑' n, P (A n) ≠ ∞) :
    P (Filter.limsup A Filter.atTop) = 0 :=
  measure_limsup_atTop_eq_zero h

-- Segundo lema: independentes e Σ P(Aₙ) = ∞ ⇒ prob. 1.
theorem borel_cantelli_2 (A : ℕ → Set Ω)
    (hA : ∀ n, MeasurableSet (A n)) (hind : iIndepSet A P)
    (h : ∑' n, P (A n) = ∞) :
    P (Filter.limsup A Filter.atTop) = 1 :=
  measure_limsup_eq_one hA hind h

/-! ## A lei forte dos grandes números: só o enunciado. -/
-- O enunciado da biblioteca, como o Lean o mostra:
set_option pp.unicode.fun true in
/--
info: @strong_law_ae : ∀ {Ω : Type u_2} {mΩ : MeasurableSpace Ω}
  {μ : Measure Ω} {E : Type u_3} [inst : NormedAddCommGroup E]
  [inst_1 : NormedSpace ℝ E] [CompleteSpace E]
  [inst_3 : MeasurableSpace E] [BorelSpace E] (X : ℕ → Ω → E),
  Integrable (X 0) μ →
    Pairwise (Function.onFun (fun x1 x2 ↦ x1 ⟂ᵢ[μ] x2) X) →
      (∀ (i : ℕ), IdentDistrib (X i) (X 0) μ μ) →
        ∀ᵐ (ω : Ω) ∂μ,
          Filter.Tendsto (fun n ↦ (↑n)⁻¹ • ∑ i ∈ Finset.range n, X i ω)
            Filter.atTop (nhds (∫ (x : Ω), X 0 x ∂μ))
-/
#guard_msgs (whitespace := lax) in
#check @ProbabilityTheory.strong_law_ae

-- Especializado a variáveis reais: a média amostral converge
-- quase certamente para E X₀.
theorem lei_forte (X : ℕ → Ω → ℝ) (hint : Integrable (X 0) P)
    (hind : Pairwise fun i j ↦ X i ⟂ᵢ[P] X j)
    (hid : ∀ i, IdentDistrib (X i) (X 0) P P) :
    ∀ᵐ ω ∂P, Filter.Tendsto
      (fun n : ℕ ↦ (∑ i ∈ Finset.range n, X i ω) / n)
      Filter.atTop (nhds P[X 0]) := by
  filter_upwards [strong_law_ae X hint hind hid] with ω hω
  simpa [div_eq_inv_mul] using hω

end Cap15.Probabilidade
