-- Cap. 15: As técnicas de demonstração do Cap. 0 em Lean.
import Mathlib

namespace Cap15.Tecnicas

/-! ## Prova direta: a soma de dois pares é par. -/
theorem par_mais_par (m n : ℤ) (hm : Even m) (hn : Even n) :
    Even (m + n) := by
  obtain ⟨a, ha⟩ := hm      -- ha : m = a + a
  obtain ⟨b, hb⟩ := hn      -- hb : n = b + b
  use a + b                 -- basta: m + n = (a+b) + (a+b)
  rw [ha, hb]
  ring

/-! ## Contrapositiva: se n² é par, então n é par. -/
theorem par_de_quadrado (n : ℤ) (h : Even (n ^ 2)) :
    Even n := by
  by_contra hn              -- hn : ¬ Even n
  rw [Int.not_even_iff_odd] at hn
  obtain ⟨k, hk⟩ := hn      -- hk : n = 2 * k + 1
  have : Odd (n ^ 2) := ⟨2 * k ^ 2 + 2 * k, by rw [hk]; ring⟩
  rw [← Int.not_even_iff_odd] at this
  exact this h

/-! ## Contradição: não existe natural maior que todos. -/
theorem sem_maximo : ¬ ∃ M : ℕ, ∀ n : ℕ, n ≤ M := by
  intro h                   -- suponha que exista
  obtain ⟨M, hM⟩ := h
  have := hM (M + 1)        -- M + 1 ≤ M
  omega                     -- absurdo aritmético

/-! ## Casos: n(n+1) é sempre par. -/
theorem produto_consecutivos (n : ℤ) : Even (n * (n + 1)) := by
  rcases Int.even_or_odd n with h | h
  · -- caso 1: n par
    exact h.mul_right (n + 1)
  · -- caso 2: n ímpar, logo n + 1 par
    have h1 : Even (n + 1) := h.add_one
    exact h1.mul_left n

/-! ## Indução: 2(0 + 1 + ⋯ + n) = n(n + 1). -/
theorem gauss (n : ℕ) :
    2 * (∑ i ∈ Finset.range (n + 1), i) = n * (n + 1) := by
  induction n with
  | zero => simp
  | succ k hi =>
    rw [Finset.sum_range_succ, mul_add, hi]
    ring

/-! ## Limite (ε-N): 1/(n+1) → 0. -/
theorem inverso_tende_a_zero :
    ∀ ε > 0, ∃ N : ℕ, ∀ n ≥ N,
      |(1 : ℝ) / (n + 1) - 0| < ε := by
  intro ε hε
  obtain ⟨N, hN⟩ := exists_nat_gt (1 / ε)   -- Arquimedes
  use N
  intro n hn
  have hn' : (N : ℝ) ≤ n := by exact_mod_cast hn
  have hpos : (0 : ℝ) < n + 1 := by positivity
  rw [sub_zero, abs_of_pos (by positivity)]
  rw [div_lt_iff₀ hpos]
  rw [div_lt_iff₀ hε] at hN
  nlinarith

/-! ## Existência e unicidade: 2x + 1 = 7 tem uma só solução. -/
theorem unica_solucao : ∃! x : ℝ, 2 * x + 1 = 7 := by
  use 3
  constructor
  · -- existência: 3 é solução
    norm_num
  · -- unicidade: toda solução é 3
    intro y hy
    linarith

end Cap15.Tecnicas
