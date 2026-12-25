-- SPDX-License-Identifier: GPL-3.0-or-later
import Evrostos.RFormula
import Evrostos.Value
import Evrostos.Word

/-! Word semantics of Anevlavis et al., Section 3, Definition 8 (doi:10.1145/3491216). -/
namespace Evrostos
universe u
variable {α : Type u}

namespace Value

noncomputable def ofProp (P : Prop) : Value := by
  classical
  exact if P then top else bottom

@[simp] theorem bit_ofProp (P : Prop) (i : Bit) : (ofProp P).bit i = true ↔ P := by
  classical
  by_cases h : P <;> simp [ofProp, h]

end Value

/-- For robust always, the respective bits hold everywhere, eventually forever,
infinitely often, and somewhere along the sequence. -/
def alwaysBitHolds (s : Nat → Value) : Bit → Prop
  | .b1 => ∀ j, (s j).bit .b1 = true
  | .b2 => ∃ k, ∀ j ≥ k, (s j).bit .b2 = true
  | .b3 => ∀ k, ∃ j ≥ k, (s j).bit .b3 = true
  | .b4 => ∃ j, (s j).bit .b4 = true

/-- A stronger bit implies every weaker bit in the index order b1 ≤ b2 ≤ b3 ≤ b4. -/
theorem alwaysBitHolds_mono (s : Nat → Value) (i j : Bit) :
    i ≤ j → alwaysBitHolds s i → alwaysBitHolds s j := by
  have h12 : alwaysBitHolds s .b1 → alwaysBitHolds s .b2 :=
    fun h => ⟨0, fun n _ => (s n).bit_mono _ _ (by decide) (h n)⟩
  have h23 : alwaysBitHolds s .b2 → alwaysBitHolds s .b3 := by
    rintro ⟨k, hk⟩ n
    exact ⟨max n k, Nat.le_max_left _ _,
      (s _).bit_mono _ _ (by decide) (hk _ (Nat.le_max_right _ _))⟩
  have h34 : alwaysBitHolds s .b3 → alwaysBitHolds s .b4 := by
    intro h
    obtain ⟨j, _, hj⟩ := h 0
    exact ⟨j, (s j).bit_mono _ _ (by decide) hj⟩
  exact Bit.monotone_of_steps h12 h23 h34 i j

/-- Aggregate an infinite sequence of five-valued valuations as in robust always.
The coordinates are the infimum of bit 1, limit inferior of bit 2, limit superior
of bit 3, and supremum of bit 4. -/
noncomputable def alwaysAggregate (s : Nat → Value) : Value :=
  OrderedCuts.value ⟨alwaysBitHolds s, alwaysBitHolds_mono s⟩

@[simp] theorem bit_alwaysAggregate (s : Nat → Value) (i : Bit) :
    (alwaysAggregate s).bit i = true ↔ alwaysBitHolds s i := OrderedCuts.bit_value _ _

/-- Valuation at the first position of an arbitrary infinite word. -/
noncomputable def value : RFormula α → Word α → Value
  | .atom a, w => Value.ofProp (w 0 a)
  | .neg φ, w => (value φ w).neg
  | .conj φ ψ, w => (value φ w).meet (value ψ w)
  | .disj φ ψ, w => (value φ w).join (value ψ w)
  | .imp φ ψ, w => (value φ w).imp (value ψ w)
  | .next φ, w => value φ (w.drop 1)
  | .eventually φ, w =>
    Value.supremum fun j => value φ (w.drop j)
  | .always φ, w =>
    alwaysAggregate fun j => value φ (w.drop j)
  | .until φ ψ, w =>
    let a := fun h => value φ (w.drop h)
    let b := fun j => value ψ (w.drop j)
    Value.supremum fun j => (b j).meet (Value.prefixInf a j)
  | .release φ ψ, w =>
    let a := fun h => value φ (w.drop h)
    let b := fun j => value ψ (w.drop j)
    let q := fun j => (b j).join (Value.prefixSup a j)
    alwaysAggregate q

variable (φ ψ : RFormula α) (w : Word α) (i : Bit)

@[simp] theorem bit_atom (a : α) : (value (.atom a) w).bit i = true ↔ w 0 a :=
  Value.bit_ofProp _ _

theorem bit_neg : (value (.neg φ) w).bit i = !(value φ w).bit .b1 := Value.bit_neg _ _
theorem bit_conj : (value (.conj φ ψ) w).bit i = true ↔
    (value φ w).bit i = true ∧ (value ψ w).bit i = true := Value.bit_meet _ _ _
theorem bit_disj : (value (.disj φ ψ) w).bit i = true ↔
    (value φ w).bit i = true ∨ (value ψ w).bit i = true := Value.bit_join _ _ _
theorem bit_imp : (value (.imp φ ψ) w).bit i = true ↔
    ∀ j, i ≤ j → (value φ w).bit j = true → (value ψ w).bit j = true := Value.bit_imp _ _ _
theorem value_next : value (.next φ) w = value φ (w.drop 1) := rfl

theorem bit_eventually : (value (.eventually φ) w).bit i = true ↔
    ∃ j, (value φ (w.drop j)).bit i = true := Value.bit_supremum _ _

theorem bit_always : (value (.always φ) w).bit i = true ↔
    alwaysBitHolds (fun j => value φ (w.drop j)) i := bit_alwaysAggregate _ _

theorem bit_until : (value (.until φ ψ) w).bit i = true ↔
    ∃ j, (value ψ (w.drop j)).bit i = true ∧
      ∀ h < j, (value φ (w.drop h)).bit i = true := by
  simp [value]

/-- At position j, the right operand contributes at j and the left operand strictly before j. -/
theorem bit_release : (value (.release φ ψ) w).bit i = true ↔
    let a := fun h => value φ (w.drop h)
    let b := fun j => value ψ (w.drop j)
    alwaysBitHolds (fun j => (b j).join (Value.prefixSup a j)) i :=
  bit_alwaysAggregate _ _

end Evrostos
