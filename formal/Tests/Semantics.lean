-- SPDX-License-Identifier: GPL-3.0-or-later
import Evrostos.Semantics

namespace Evrostos.Tests

inductive Atom where
  | p | q
  deriving DecidableEq

def word (p q : Nat → Prop) : Word Atom
  | n, .p => p n
  | n, .q => q n

def p := RFormula.atom Atom.p
def q := RFormula.atom Atom.q

/-- Test all four published always cuts on one atom of a specified word. -/
private theorem always_atom_eq (w : Word Atom) (a : Atom) (v : Value)
    (h1 : (∀ j, w j a) ↔ v.bit .b1 = true)
    (h2 : (∃ k, ∀ j ≥ k, w j a) ↔ v.bit .b2 = true)
    (h3 : (∀ k, ∃ j ≥ k, w j a) ↔ v.bit .b3 = true)
    (h4 : (∃ j, w j a) ↔ v.bit .b4 = true) :
    value (.always (.atom a)) w = v := by
  apply Value.ext_bits
  intro i
  rw [bit_always]
  cases i <;> simpa only [alwaysBitHolds, bit_atom, Word.drop_apply, Nat.zero_add]

theorem always_never (w : Word Atom) (a : Atom) (h : ∀ n, ¬ w n a) :
    value (.always (.atom a)) w = .v0000 := by
  apply always_atom_eq <;> simp [h, Value.bit]
  exact fun k => ⟨k, Nat.le_refl _⟩

theorem always_once : value (.always p) (word (· = 0) (fun _ => False)) = .v0001 := by
  apply always_atom_eq
  · simp [word, Value.bit]
    exact ⟨1, by decide⟩
  · simp only [word, Value.bit, Bool.false_eq_true, iff_false]
    rintro ⟨k, hk⟩
    have := hk (k + 1) (by omega)
    omega
  · simp only [word, Value.bit, Bool.false_eq_true, iff_false]
    intro h
    obtain ⟨j, hj, heq⟩ := h 1
    omega
  · simp [word, Value.bit]

/-- Alternating positions meet every future threshold but fail permanence at every threshold. -/
theorem always_alternating :
    value (.always p) (word (fun n => n % 2 = 0) (fun _ => False)) = .v0011 := by
  apply always_atom_eq
  · simp only [word, Value.bit, Bool.false_eq_true, iff_false]
    intro h
    have := h 1
    omega
  · simp only [word, Value.bit, Bool.false_eq_true, iff_false]
    rintro ⟨k, hk⟩
    have := hk (2 * k + 1) (by omega)
    omega
  · simp only [word, Value.bit, iff_true]
    exact fun k => ⟨2 * k, by omega, by omega⟩
  · simp only [word, Value.bit, iff_true]
    exact ⟨0, rfl⟩

def rising := word (0 < ·) (fun _ => False)

theorem always_rising : value (.always p) rising = .v0111 := by
  apply always_atom_eq
  · simp [rising, word, Value.bit]
  · simp only [rising, word, Value.bit, iff_true]
    exact ⟨1, fun _ hj => hj⟩
  · simp only [rising, word, Value.bit, iff_true]
    exact fun k => ⟨k + 1, by omega, by omega⟩
  · simp [rising, word, Value.bit]
    exact ⟨1, by decide⟩

theorem always_everywhere :
    value (.always p) (word (fun _ => True) (fun _ => False)) = .v1111 := by
  apply always_atom_eq <;> simp [word, Value.bit]
  exact fun k => ⟨k, Nat.le_refl _⟩

theorem neg_intermediate : value (.neg (.always p)) rising = .v1111 := by
  change (value (.always p) rising).neg = _
  rw [always_rising]
  rfl

/-- The inner implication compares 0111 with 0000 on the same word. -/
theorem nested_implication :
    value (.neg (.imp (.always p) (.always q))) rising = .v1111 := by
  change ((value (.always p) rising).imp (value (.always q) rising)).neg = _
  rw [always_rising, q, always_never rising .q (fun _ => id)]
  rfl

/-- At time zero no left operand is required. -/
theorem until_now :
    value (.until p q) (word (fun _ => False) (· = 0)) = .v1111 := by
  apply (Value.eq_top_iff _).mpr
  apply (bit_until ..).mpr
  exact ⟨0, (bit_atom ..).mpr rfl, fun _ h => (Nat.not_lt_zero _ h).elim⟩

/-- The only right-hand witness is at 2, and p holds at both earlier positions. -/
theorem until_later :
    value (.until p q) (word (· < 2) (· = 2)) = .v1111 := by
  apply (Value.eq_top_iff _).mpr
  apply (bit_until ..).mpr
  refine ⟨2, (bit_atom ..).mpr rfl, fun h hj => (bit_atom ..).mpr ?_⟩
  simpa [Word.drop, word] using hj

/-- Missing the left operand at position 1 rules out the only right-hand witness. -/
theorem until_gap :
    value (.until p q) (word (· = 0) (· = 2)) = .v0000 := by
  apply Value.ext_bits
  intro i
  simp [bit_until, p, q, word]
  exact ⟨1, by decide, by decide⟩

/-- With q false everywhere, an occurrence of p at n releases only positions after n. -/
theorem release_at (n : Nat) :
    value (.release p q) (word (· = n) (fun _ => False)) = .v0111 := by
  apply Value.ext_bits
  intro i
  rw [bit_release]
  cases i <;> simp only [alwaysBitHolds, Value.bit_join, Value.bit_prefixSup, p, q, bit_atom,
    Word.drop_apply, Nat.zero_add, word, false_or] <;> simp [Value.bit]
  case b1 =>
    exact ⟨0, by omega⟩
  case b2 => exact ⟨n + 1, fun _ hj => hj⟩
  case b3 => exact fun k => ⟨k + n + 1, by omega, by omega⟩
  case b4 => exact ⟨n + 1, by omega⟩

theorem release_now :
    value (.release p q) (word (· = 0) (fun _ => False)) = .v0111 := release_at 0

theorem release_later :
    value (.release p q) (word (· = 3) (fun _ => False)) = .v0111 := release_at 3

/-- The right operand covers every position up to and including the left witness. -/
theorem release_covered (n : Nat) :
    value (.release p q) (word (· = n) (· ≤ n)) = .v1111 := by
  apply (Value.eq_top_iff _).mpr
  rw [bit_release]
  simp [alwaysBitHolds, p, q, word]
  omega

theorem next_rising : value (.next p) rising = .v1111 := by
  apply (Value.eq_top_iff _).mpr
  rw [value_next]
  exact (bit_atom ..).mpr (Nat.zero_lt_succ 0)

theorem eventually_once :
    value (.eventually q) (word (fun _ => False) (· = 3)) = .v1111 := by
  apply (Value.eq_top_iff _).mpr
  exact (bit_eventually ..).mpr ⟨3, (bit_atom ..).mpr rfl⟩

end Evrostos.Tests
