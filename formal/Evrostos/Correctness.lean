-- SPDX-License-Identifier: GPL-3.0-or-later
import Evrostos.Semantics
import Evrostos.TemporalLemmas
import Evrostos.Translate
import Lasso.LTL.Semantics

namespace Evrostos
open Lasso (Formula)
open Lasso.Formula (directSatisfies)
universe u

section Suffixes
variable {α : Type u} (w : Word α) (p : Formula α)

/-- Both word representations evaluate offset n of suffix k at position n + k. -/
theorem lentil_drop_eq (k : Nat) : Lentil.exec.drop k w = w.drop k := rfl

/-- FG holds when some absolute threshold starts a suffix satisfying p everywhere. -/
theorem satisfies_eventually_always :
    directSatisfies w (.eventually (.always p)) ↔
      ∃ k, ∀ j ≥ k, directSatisfies (w.drop j) p := by
  simp only [directSatisfies, lentil_drop_eq, Word.drop_drop]
  exact exists_congr fun k =>
    Temporal.forall_offset_iff (fun j => directSatisfies (w.drop j) p) k

/-- GF holds when p has a witness at or beyond every absolute threshold. -/
theorem satisfies_always_eventually :
    directSatisfies w (.always (.eventually p)) ↔
      ∀ k, ∃ j ≥ k, directSatisfies (w.drop j) p := by
  simp only [directSatisfies, lentil_drop_eq, Word.drop_drop]
  exact forall_congr' fun k =>
    Temporal.exists_offset_iff (fun j => directSatisfies (w.drop j) p) k

end Suffixes

/-- Each projected LTL formula holds precisely when its bit in the robust word valuation is true. -/
theorem translate_correct {α : Type u} (φ : RFormula α) (w : Word α) (i : Bit) :
    (value φ w).bit i = true ↔ directSatisfies w ((translate φ).get i) := by
  induction φ generalizing w i with
  | atom a =>
    rw [bit_atom]
    cases i <;> rfl
  | neg φ ih =>
    rw [bit_neg, Bool.not_eq_true', ← Bool.not_eq_true]
    cases i <;> exact not_congr (ih w .b1)
  | conj φ ψ ihφ ihψ =>
    rw [bit_conj, ihφ w i, ihψ w i]
    cases i <;> rfl
  | disj φ ψ ihφ ihψ =>
    rw [bit_disj, ihφ w i, ihψ w i]
    cases i <;> rfl
  | imp φ ψ ihφ ihψ =>
    -- Enumerating j ≥ i gives the suffix of ordinary implications starting at i.
    rw [bit_imp, Bit.forall_iff]
    cases i <;> simp +decide [ihφ, ihψ, translate, Projections.get, directSatisfies]
  | next φ ih =>
    rw [value_next, ih (w.drop 1) i]
    cases i <;> rfl
  | eventually φ ih =>
    rw [bit_eventually]
    simp only [ih]
    cases i <;> rfl
  | always φ ih =>
    rw [bit_always]
    cases i with
    | b1 => exact forall_congr' fun j => ih (w.drop j) .b1
    | b2 =>
      simp only [alwaysBitHolds, ih]
      exact (satisfies_eventually_always w _).symm
    | b3 =>
      simp only [alwaysBitHolds, ih]
      exact (satisfies_always_eventually w _).symm
    | b4 => exact exists_congr fun j => ih (w.drop j) .b4
  | «until» φ ψ ihφ ihψ =>
    rw [bit_until]
    simp only [ihφ, ihψ]
    cases i <;> rfl
  | release φ ψ ihφ ihψ =>
    let A := fun i j => directSatisfies (w.drop j) ((translate φ).get i)
    let B := fun i j => directSatisfies (w.drop j) ((translate ψ).get i)
    rw [bit_release]
    cases i <;> simp only [alwaysBitHolds, Value.bit_join, Value.bit_prefixSup, ihφ, ihψ]
    case b1 => rfl
    case b2 =>
      exact (Temporal.eventually_always_release (A .b2) (B .b2)).trans
        (or_congr Iff.rfl (satisfies_eventually_always w _).symm)
    case b3 =>
      exact (Temporal.always_eventually_release (A .b3) (B .b3)).trans
        (or_congr Iff.rfl (satisfies_always_eventually w _).symm)
    case b4 => exact Temporal.eventually_release (A .b4) (B .b4)

/-- Satisfaction of a stronger translated projection implies satisfaction of each weaker one. -/
theorem translated_projections_mono {α : Type u} (φ : RFormula α) (w : Word α) {i j : Bit}
    (order : i ≤ j) :
    directSatisfies w ((translate φ).get i) → directSatisfies w ((translate φ).get j) := by
  intro holds
  exact (translate_correct φ w j).mp
    ((value φ w).bit_mono i j order ((translate_correct φ w i).mpr holds))

/-- Correctness for Lasso's satisfaction semantics through negation normal form. -/
theorem translate_correct_normalized {α : Type u} (φ : RFormula α) (w : Word α) (i : Bit) :
    (value φ w).bit i = true ↔ Formula.satisfies w ((translate φ).get i) :=
  (translate_correct φ w i).trans (Formula.directSatisfies_eq_satisfies w _)

end Evrostos
