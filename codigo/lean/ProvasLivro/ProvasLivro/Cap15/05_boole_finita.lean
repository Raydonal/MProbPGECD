-- Cap. 15: Desigualdade de Boole finita, por indução.
import Mathlib

open MeasureTheory

namespace Cap15.BooleFinita

variable {Ω : Type*} [MeasurableSpace Ω] (P : Measure Ω)

/-! ## Uma tentativa que falha: linarith não serve em [0, ∞]. -/
/--
error: linarith failed to find a contradiction
case succ
Ω : Type u_1
inst✝ : MeasurableSpace Ω
P : Measure Ω
A : ℕ → Set Ω
k : ℕ
hi : P (⋃ i ∈ Finset.range k, A i) ≤ ∑ i ∈ Finset.range k, P (A i)
a✝ : ∑ x ∈ Finset.range k, P (A x) + P (A k) < P (⋃ i ∈ Finset.range (k + 1), A i)
⊢ False
failed
-/
#guard_msgs in
example (A : ℕ → Set Ω) (n : ℕ) :
    P (⋃ i ∈ Finset.range n, A i) ≤
      ∑ i ∈ Finset.range n, P (A i) := by
  induction n with
  | zero => simp
  | succ k hi =>
    rw [Finset.sum_range_succ]
    linarith

/-! ## A prova: separar o último conjunto e usar Boole para dois. -/
theorem boole_finita (A : ℕ → Set Ω) (n : ℕ) :
    P (⋃ i ∈ Finset.range n, A i) ≤
      ∑ i ∈ Finset.range n, P (A i) := by
  induction n with
  | zero => simp                 -- P ∅ = 0 ≤ 0
  | succ k hi =>
    -- range (k+1) = insert k (range k)
    rw [Finset.range_add_one, Finset.set_biUnion_insert,
      Finset.sum_insert Finset.notMem_range_self]
    calc P (A k ∪ ⋃ i ∈ Finset.range k, A i)
        ≤ P (A k) + P (⋃ i ∈ Finset.range k, A i) :=
          measure_union_le _ _   -- Boole para dois
      _ ≤ P (A k) + ∑ i ∈ Finset.range k, P (A i) := by
          gcongr                 -- hipótese de indução hi

end Cap15.BooleFinita
