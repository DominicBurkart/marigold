module
public import Aeneas
public import MarigoldProofs.Generated
@[expose] public section

open Aeneas Aeneas.Std Result ControlFlow
open marigold_grammar

namespace MarigoldProofs

/-- While `k ≤ n` every factor is at least one, so the product only grows. -/
theorem descFactorial_le_of_le {n i k : Nat} (hik : i ≤ k) (hkn : k ≤ n) :
    n.descFactorial i ≤ n.descFactorial k := by
  induction k, hik using Nat.le_induction with
  | base => exact Nat.le_refl _
  | succ m _ ih =>
    rw [Nat.descFactorial_succ]
    exact le_trans (ih (by omega)) (Nat.le_mul_of_pos_left _ (by omega))

/-- `falling_factorial_u64 n k` returns `n (n-1) ... (n-k+1)` exactly, and `none`
only when that number does not fit in a `u64`. It never fails or diverges. -/
theorem falling_factorial_u64_spec (n k : Std.U64) :
    complexity.falling_factorial_u64 n k ⦃ r =>
      match r with
      | some v => v.val = n.val.descFactorial k.val
      | none => U64.max < n.val.descFactorial k.val ⦄ := by
  unfold complexity.falling_factorial_u64
  split
  · rename_i h
    have : n.val < k.val := by scalar_tac
    simp [Nat.descFactorial_eq_zero_iff_lt.mpr this]
  · rename_i h
    have hkn : k.val ≤ n.val := by scalar_tac
    unfold complexity.falling_factorial_u64_loop
    apply loop.spec_decr_nat
      (measure := fun (s : Std.U64 × Std.U64 × Std.U64) => s.2.2.val)
      (inv := fun (s : Std.U64 × Std.U64 × Std.U64) =>
        s.2.2.val ≤ k.val ∧ s.2.1.val = n.val - (k.val - s.2.2.val) ∧
        s.1.val = n.val.descFactorial (k.val - s.2.2.val))
    · rintro ⟨result, current, remaining⟩ ⟨hr, hc, hres⟩
      simp only at hr hc hres
      unfold complexity.falling_factorial_u64_loop.body
      dsimp only
      split
      · rename_i hpos
        have hpos' : 0 < remaining.val := by scalar_tac
        -- The next product is the falling factorial one step longer.
        have hstep : result.val * current.val =
            n.val.descFactorial (k.val - remaining.val + 1) := by
          rw [Nat.descFactorial_succ, hres, hc, Nat.mul_comm]
        have hmul := U64.checked_mul_bv_spec result current
        cases hm : U64.checked_mul result current with
        | none =>
          simp only [hm] at hmul
          have := descFactorial_le_of_le (n := n.val) (i := k.val - remaining.val + 1)
            (k := k.val) (by omega) hkn
          rw [hstep] at hmul
          simp [lift]
          omega
        | some product =>
          simp only [hm] at hmul
          simp [lift]
          -- Neither subtraction can underflow.
          have hcur : 1 ≤ current.val := by omega
          have hrem : 1 ≤ remaining.val := by omega
          step*
          have hi : k.val - remaining1.val = k.val - remaining.val + 1 := by omega
          refine ⟨by omega, by omega, ?_, by omega⟩
          rw [hi, ← hstep]
          exact hmul.2.1
      · rename_i hzero
        have : remaining.val = 0 := by scalar_tac
        simp [this] at hres
        simpa using hres
    · simp

/-- It is zero exactly when `k > n`. -/
theorem falling_factorial_u64_eq_zero_iff (n k : Std.U64) :
    complexity.falling_factorial_u64 n k ⦃ r =>
      (∃ v, r = some v ∧ v.val = 0) ↔ n.val < k.val ⦄ := by
  apply WP.spec_mono (falling_factorial_u64_spec n k)
  intro r hr
  have zero : n.val.descFactorial k.val = 0 ↔ n.val < k.val :=
    Nat.descFactorial_eq_zero_iff_lt
  cases r with
  | none =>
    have : n.val.descFactorial k.val ≠ 0 := by
      simp only at hr
      omega
    constructor
    · rintro ⟨v, h, _⟩
      cases h
    · intro h
      exact absurd (zero.mpr h) this
  | some v =>
    simp only at hr
    constructor
    · rintro ⟨w, h, hw⟩
      cases h
      exact zero.mp (hr ▸ hw)
    · intro h
      exact ⟨v, rfl, hr.trans (zero.mpr h)⟩

end MarigoldProofs
