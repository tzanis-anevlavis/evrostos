-- SPDX-License-Identifier: GPL-3.0-or-later
import Evrostos.Projections

/-! The truth algebra of rLTL (Anevlavis et al., Section 3). -/
namespace Evrostos

inductive Value where
  | v0000 | v0001 | v0011 | v0111 | v1111
  deriving DecidableEq, Repr

namespace Bit

def leq : Bit → Bit → Bool
  | .b1, _ | _, .b4 | .b2, .b2 | .b2, .b3 | .b3, .b3 => true
  | _, _ => false

instance : LE Bit := ⟨fun i j => i.leq j = true⟩
instance (i j : Bit) : Decidable (i ≤ j) := inferInstanceAs (Decidable (i.leq j = true))

theorem forall_iff (P : Bit → Prop) :
    (∀ i, P i) ↔ P .b1 ∧ P .b2 ∧ P .b3 ∧ P .b4 := by
  constructor
  · intro h
    exact ⟨h _, h _, h _, h _⟩
  · rintro ⟨h1, h2, h3, h4⟩ i
    cases i <;> assumption

/-- On the four-element index chain it suffices to prove the three adjacent implications. -/
theorem monotone_of_steps {P : Bit → Prop}
    (h12 : P .b1 → P .b2) (h23 : P .b2 → P .b3) (h34 : P .b3 → P .b4)
    (i j : Bit) : i ≤ j → P i → P j := by
  intro hij h
  cases i <;> cases j <;> first
    | exact h
    | exact h12 h
    | exact h23 h
    | exact h34 h
    | exact h23 (h12 h)
    | exact h34 (h23 h)
    | exact h34 (h23 (h12 h))
    | contradiction

end Bit

namespace Value

abbrev bottom := v0000
abbrev top := v1111

def bit : Value → Bit → Bool
  | .v1111, _ => true
  | .v0111, .b2 | .v0111, .b3 | .v0111, .b4 => true
  | .v0011, .b3 | .v0011, .b4 | .v0001, .b4 => true
  | _, _ => false

/-- Comparison in the chain 0000 ≤ 0001 ≤ 0011 ≤ 0111 ≤ 1111. -/
def leq : Value → Value → Bool
  | .v0000, _ | _, .v1111 => true
  | .v0001, .v0001 | .v0001, .v0011 | .v0001, .v0111 => true
  | .v0011, .v0011 | .v0011, .v0111 | .v0111, .v0111 => true
  | _, _ => false

instance : LE Value := ⟨fun a b => a.leq b = true⟩
instance (a b : Value) : Decidable (a ≤ b) := inferInstanceAs (Decidable (a.leq b = true))

theorem leq_iff_le (a b : Value) : a.leq b = true ↔ a ≤ b := Iff.rfl
theorem le_refl (a : Value) : a ≤ a := by cases a <;> decide
theorem le_antisymm (a b : Value) : a ≤ b → b ≤ a → a = b := by
  cases a <;> cases b <;> decide
theorem le_trans (a b c : Value) : a ≤ b → b ≤ c → a ≤ c := by
  cases a <;> cases b <;> cases c <;> decide
theorem le_total (a b : Value) : a ≤ b ∨ b ≤ a := by cases a <;> cases b <;> decide

theorem bit_mono (a : Value) (i j : Bit) : i ≤ j → a.bit i = true → a.bit j = true := by
  cases a <;> cases i <;> cases j <;> decide

theorem le_iff_bits (a b : Value) :
    a ≤ b ↔ ∀ i, a.bit i = true → b.bit i = true := by
  rw [Bit.forall_iff]
  cases a <;> cases b <;> decide

theorem ext_bits {a b : Value} (h : ∀ i, a.bit i = true ↔ b.bit i = true) : a = b :=
  le_antisymm a b ((le_iff_bits a b).mpr fun i => (h i).mp)
    ((le_iff_bits b a).mpr fun i => (h i).mpr)

@[simp] theorem bit_top (i : Bit) : top.bit i = true := by cases i <;> rfl
@[simp] theorem bit_bottom (i : Bit) : bottom.bit i = false := by cases i <;> rfl
theorem eq_top_iff (v : Value) : v = top ↔ v.bit .b1 = true := by cases v <;> decide
theorem eq_bottom_iff (v : Value) : v = bottom ↔ v.bit .b4 = false := by cases v <;> decide

def meet (a b : Value) := if a ≤ b then a else b
def join (a b : Value) := if a ≤ b then b else a
def neg (a : Value) := if a = top then bottom else top
def imp (a b : Value) := if a ≤ b then top else b

@[simp] theorem bit_meet (a b : Value) (i : Bit) :
    (meet a b).bit i = true ↔ a.bit i = true ∧ b.bit i = true := by
  cases a <;> cases b <;> cases i <;> decide
@[simp] theorem bit_join (a b : Value) (i : Bit) :
    (join a b).bit i = true ↔ a.bit i = true ∨ b.bit i = true := by
  cases a <;> cases b <;> cases i <;> decide
theorem bit_neg (a : Value) (i : Bit) : (neg a).bit i = !(a.bit .b1) := by
  cases a <;> cases i <;> rfl

/-- Each projected implication includes the ordinary implications at all weaker bits. -/
theorem bit_imp (a b : Value) (i : Bit) :
    (imp a b).bit i = true ↔ ∀ j, i ≤ j → a.bit j = true → b.bit j = true := by
  rw [Bit.forall_iff]
  cases a <;> cases b <;> cases i <;> decide

end Value

/-- Four propositions with the implications required of a robust valuation. -/
structure OrderedCuts where
  holds : Bit → Prop
  monotone : ∀ i j, i ≤ j → holds i → holds j

namespace OrderedCuts

noncomputable def value (c : OrderedCuts) : Value := by
  classical
  exact if c.holds .b1 then .v1111 else if c.holds .b2 then .v0111
    else if c.holds .b3 then .v0011 else if c.holds .b4 then .v0001 else .v0000

@[simp] theorem bit_value (c : OrderedCuts) (i : Bit) : c.value.bit i = true ↔ c.holds i := by
  classical
  have h12 := c.monotone .b1 .b2 (by decide)
  have h23 := c.monotone .b2 .b3 (by decide)
  have h34 := c.monotone .b3 .b4 (by decide)
  cases i <;> unfold value <;> split <;> (repeat' split) <;> simp_all [Value.bit]

theorem unique (c : OrderedCuts) (v : Value) (h : ∀ i, v.bit i = true ↔ c.holds i) :
    v = c.value := Value.ext_bits fun i => (h i).trans (c.bit_value i).symm

end OrderedCuts

namespace Value
universe u
variable {ι : Sort u}

/-- Infimum of an indexed family. A bit holds if every member has it. -/
noncomputable def infimum (f : ι → Value) : Value :=
  OrderedCuts.value ⟨fun i => ∀ x, (f x).bit i = true,
    fun i j hij h x => bit_mono (f x) i j hij (h x)⟩

/-- Supremum of an indexed family. A bit holds if some member has it. -/
noncomputable def supremum (f : ι → Value) : Value :=
  OrderedCuts.value ⟨fun i => ∃ x, (f x).bit i = true,
    fun i j hij ⟨x, hx⟩ => ⟨x, bit_mono (f x) i j hij hx⟩⟩

@[simp] theorem bit_infimum (f : ι → Value) (i : Bit) :
    (infimum f).bit i = true ↔ ∀ x, (f x).bit i = true := OrderedCuts.bit_value _ _
@[simp] theorem bit_supremum (f : ι → Value) (i : Bit) :
    (supremum f).bit i = true ↔ ∃ x, (f x).bit i = true := OrderedCuts.bit_value _ _

theorem le_infimum_iff (a : Value) (f : ι → Value) :
    a ≤ infimum f ↔ ∀ x, a ≤ f x := by
  constructor
  · intro h x
    exact (le_iff_bits _ _).mpr fun i hi =>
      (bit_infimum f i).mp ((le_iff_bits _ _).mp h i hi) x
  · intro h
    exact (le_iff_bits _ _).mpr fun i hi =>
      (bit_infimum f i).mpr fun x => (le_iff_bits _ _).mp (h x) i hi

theorem supremum_le_iff (f : ι → Value) (a : Value) :
    supremum f ≤ a ↔ ∀ x, f x ≤ a := by
  constructor
  · intro h x
    exact (le_iff_bits _ _).mpr fun i hi =>
      (le_iff_bits _ _).mp h i ((bit_supremum f i).mpr ⟨x, hi⟩)
  · intro h
    apply (le_iff_bits _ _).mpr
    intro i hi
    obtain ⟨x, hx⟩ := (bit_supremum f i).mp hi
    exact (le_iff_bits _ _).mp (h x) i hx

theorem infimum_empty (f : ι → Value) (empty : ι → False) : infimum f = top :=
  (eq_top_iff _).mpr ((bit_infimum _ _).mpr fun x => (empty x).elim)
theorem supremum_empty (f : ι → Value) (empty : ι → False) : supremum f = bottom := by
  apply ext_bits
  intro i
  simp only [bit_supremum, bit_bottom, Bool.false_eq_true, iff_false]
  exact fun ⟨x, _⟩ => empty x

/-- Positions strictly before j are indexed by Fin j. -/
noncomputable def prefixInf (f : Nat → Value) (j : Nat) := infimum fun h : Fin j => f h.val
noncomputable def prefixSup (f : Nat → Value) (j : Nat) := supremum fun h : Fin j => f h.val

@[simp] theorem bit_prefixInf (f : Nat → Value) (j : Nat) (i : Bit) :
    (prefixInf f j).bit i = true ↔ ∀ h < j, (f h).bit i = true := by
  exact (bit_infimum _ _).trans ⟨fun H h hj => H ⟨h, hj⟩, fun H h => H h h.isLt⟩
@[simp] theorem bit_prefixSup (f : Nat → Value) (j : Nat) (i : Bit) :
    (prefixSup f j).bit i = true ↔ ∃ h < j, (f h).bit i = true := by
  exact (bit_supremum _ _).trans ⟨fun ⟨h, H⟩ => ⟨h, h.isLt, H⟩,
    fun ⟨h, hj, H⟩ => ⟨⟨h, hj⟩, H⟩⟩

@[simp] theorem prefixInf_zero (f : Nat → Value) : prefixInf f 0 = top :=
  infimum_empty _ Fin.elim0
@[simp] theorem prefixSup_zero (f : Nat → Value) : prefixSup f 0 = bottom :=
  supremum_empty _ Fin.elim0

end Value
end Evrostos
