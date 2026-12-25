-- SPDX-License-Identifier: GPL-3.0-or-later
namespace Evrostos
universe u

/-- At position n, w n a states that proposition a holds. -/
abbrev Word (α : Type u) := Nat → α → Prop

namespace Word
variable {α : Type u}

def drop (w : Word α) (k : Nat) : Word α := fun n => w (n + k)

@[simp] theorem drop_zero (w : Word α) : w.drop 0 = w := rfl
@[simp] theorem drop_apply (w : Word α) (k n : Nat) (a : α) :
    w.drop k n a ↔ w (n + k) a := Iff.rfl

@[simp] theorem drop_drop (w : Word α) (k j : Nat) :
    (w.drop k).drop j = w.drop (k + j) := by
  funext n
  simp only [drop, Nat.add_assoc, Nat.add_comm j k]

end Word
end Evrostos
