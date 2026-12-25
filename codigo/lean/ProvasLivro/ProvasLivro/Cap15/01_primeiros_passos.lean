-- Cap. 15: Primeiros passos: proposições, provas e táticas.
import Mathlib

namespace Cap15.PrimeirosPassos

-- Um termo e o seu tipo.
#check (2 : ℕ)          -- 2 : ℕ
#check (2 : ℝ) + 3      -- 2 + 3 : ℝ
#check 2 + 2 = 4        -- 2 + 2 = 4 : Prop

-- Uma prova de 2 + 2 = 4 é um termo desse tipo.
theorem dois_mais_dois : 2 + 2 = 4 := rfl

-- Implicação é função: de uma prova de p, uma de q.
theorem modus_ponens (p q : Prop) (hp : p) (hpq : p → q) :
    q := hpq hp

-- O mesmo resultado, construído por táticas.
theorem modus_ponens' (p q : Prop) (hp : p) (hpq : p → q) :
    q := by
  apply hpq   -- objetivo passa de q para p
  exact hp    -- p é exatamente a hipótese hp

-- O estado da prova: hipóteses acima de ⊢, objetivo abaixo.
/--
trace: p q : Prop
hp : p
hpq : p → q
⊢ q
---
trace: p q : Prop
hp : p
hpq : p → q
⊢ p
-/
#guard_msgs in
example (p q : Prop) (hp : p) (hpq : p → q) : q := by
  trace_state   -- antes: o objetivo é q
  apply hpq
  trace_state   -- depois de apply hpq: o objetivo é p
  exact hp

-- Conjunção: constructor divide o objetivo em dois.
theorem e_comuta (p q : Prop) : p ∧ q → q ∧ p := by
  intro h            -- h : p ∧ q
  obtain ⟨hp, hq⟩ := h
  constructor
  · exact hq
  · exact hp

-- Disjunção: cases sobre a hipótese.
theorem ou_comuta (p q : Prop) : p ∨ q → q ∨ p := by
  intro h
  rcases h with hp | hq
  · right
    exact hp
  · left
    exact hq

-- Quantificadores: ∀ se introduz com intro, ∃ com use.
theorem existe_maior : ∀ n : ℕ, ∃ m : ℕ, n < m := by
  intro n
  use n + 1
  omega

-- Reescrever com igualdades: rw.
example (a b c : ℝ) (h₁ : a = b) (h₂ : b = c) : a = c := by
  rw [h₁, h₂]

-- Automação: linarith, nlinarith, positivity, simp.
example (x y : ℝ) (h₁ : x ≤ y) (h₂ : y < 3) : x < 3 := by
  linarith

example (x : ℝ) : 0 ≤ x ^ 2 + 1 := by
  positivity

end Cap15.PrimeirosPassos
