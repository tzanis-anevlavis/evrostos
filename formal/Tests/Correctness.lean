-- SPDX-License-Identifier: GPL-3.0-or-later
import Evrostos.Correctness
import Tests.Semantics

namespace Evrostos.Tests
open Lasso.Formula (directSatisfies)

/-- On the alternating word, GF p holds and FG p fails. -/
theorem translated_always_alternating :
    let w := word (fun n => n % 2 = 0) (fun _ => False)
    let projections := translate (.always p)
    ¬ directSatisfies w (projections.get .b2) ∧ directSatisfies w (projections.get .b3) := by
  constructor
  · rw [← translate_correct (.always p) _ .b2, always_alternating]
    decide
  · rw [← translate_correct (.always p) _ .b3, always_alternating]
    rfl

/-- Negating the implication on the rising word satisfies every translated projection. -/
theorem translated_nested_implication (i : Bit) :
    directSatisfies rising ((translate (.neg (.imp (.always p) (.always q)))).get i) := by
  rw [← translate_correct, nested_implication]
  exact Value.bit_top i

/-- The right operand witnesses until immediately, even with a constantly false left operand. -/
theorem translated_until_now (i : Bit) :
    directSatisfies (word (fun _ => False) (· = 0)) ((translate (.until p q)).get i) := by
  rw [← translate_correct, until_now]
  exact Value.bit_top i

/-- A single left occurrence with q always false gives 0111 at every choice of occurrence time. -/
theorem translated_release_at (n : Nat) (i : Bit) :
    directSatisfies (word (· = n) (fun _ => False)) ((translate (.release p q)).get i) ↔
      Value.v0111.bit i = true := by
  rw [← translate_correct, release_at]

end Evrostos.Tests
