-- Cap. 15: Conjuntos, imagens inversas e σ-álgebras na Mathlib.
import Mathlib

open Set MeasureTheory

namespace Cap15.Conjuntos

variable {Ω : Type*}

/-! ## Igualdade de conjuntos por extensionalidade. -/
theorem de_morgan (A B : Set Ω) : (A ∪ B)ᶜ = Aᶜ ∩ Bᶜ := by
  ext ω                     -- ω ∈ (A ∪ B)ᶜ ↔ ω ∈ Aᶜ ∩ Bᶜ
  simp only [mem_compl_iff, mem_union, mem_inter_iff]
  tauto

-- A mesma lei, já provada na biblioteca.
example (A B : Set Ω) : (A ∪ B)ᶜ = Aᶜ ∩ Bᶜ := compl_union A B

/-! ## Inclusão: intro de um ponto genérico. -/
theorem inter_sub (A B : Set Ω) : A ∩ B ⊆ A := by
  intro ω hω               -- hω : ω ∈ A ∩ B
  exact hω.1

/-! ## A imagem inversa preserva as operações. -/
theorem preimagem_uniao {E : Type*} (X : Ω → E)
    (B C : Set E) : X ⁻¹' (B ∪ C) = X ⁻¹' B ∪ X ⁻¹' C := by
  ext ω
  simp

theorem preimagem_compl {E : Type*} (X : Ω → E) (B : Set E) :
    X ⁻¹' Bᶜ = (X ⁻¹' B)ᶜ := by
  ext ω
  simp

/-! ## σ-álgebras: MeasurableSpace e MeasurableSet. -/
section Sigma

variable [MeasurableSpace Ω]

-- Diferença de mensuráveis é mensurável: A \ B = A ∩ Bᶜ.
theorem dif_mensuravel {A B : Set Ω} (hA : MeasurableSet A)
    (hB : MeasurableSet B) : MeasurableSet (A \ B) := by
  rw [Set.sdiff_eq]
  exact hA.inter hB.compl

-- União enumerável de mensuráveis é mensurável.
example (A : ℕ → Set Ω) (h : ∀ n, MeasurableSet (A n)) :
    MeasurableSet (⋃ n, A n) :=
  MeasurableSet.iUnion h

-- Variável aleatória real: função mensurável Ω → ℝ.
theorem evento_de_va (X : Ω → ℝ) (hX : Measurable X)
    (a : ℝ) : MeasurableSet {ω | X ω ≤ a} :=
  hX measurableSet_Iic

-- A soma de variáveis aleatórias é variável aleatória.
example (X Y : Ω → ℝ) (hX : Measurable X) (hY : Measurable Y) :
    Measurable (fun ω ↦ X ω + Y ω) := by
  fun_prop

end Sigma

end Cap15.Conjuntos
