-- SPDX-License-Identifier: GPL-3.0-or-later
import Evrostos.Translate

namespace Evrostos.Tests.Translation
open Lasso (Formula)
universe u
variable {α : Type u}

/-- Use four arbitrary entries so permuting any two projections changes the statement. -/
theorem get_mk (a b c d : α) (i : Bit) :
    (Projections.mk a b c d).get i = (match i with
      | .b1 => a | .b2 => b | .b3 => c | .b4 => d) := by
  cases i <;> rfl

section Rules
variable (φ ψ : RFormula α) (i : Bit)

theorem atom_rule (p : α) : (translate (.atom p)).get i = .atom p := by
  cases i <;> rfl

theorem neg_rule : (translate (.neg φ)).get i = .not (translate φ).b1 := by
  cases i <;> rfl

theorem conj_rule :
    (translate (.conj φ ψ)).get i = .and ((translate φ).get i) ((translate ψ).get i) := by
  cases i <;> rfl

theorem disj_rule :
    (translate (.disj φ ψ)).get i = .or ((translate φ).get i) ((translate ψ).get i) := by
  cases i <;> rfl

/-- Expand the suffixes independently to pin down their nesting and operand order. -/
theorem imp_rule :
    let a := translate φ
    let b := translate ψ
    let d1 := Formula.implies a.b1 b.b1
    let d2 := Formula.implies a.b2 b.b2
    let d3 := Formula.implies a.b3 b.b3
    let d4 := Formula.implies a.b4 b.b4
    translate (.imp φ ψ) =
      ⟨.and d1 (.and d2 (.and d3 d4)), .and d2 (.and d3 d4), .and d3 d4, d4⟩ := rfl

theorem next_rule : (translate (.next φ)).get i = .next ((translate φ).get i) := by
  cases i <;> rfl

theorem eventually_rule :
    (translate (.eventually φ)).get i = .eventually ((translate φ).get i) := by
  cases i <;> rfl

theorem always_rule :
    let a := translate φ
    translate (.always φ) =
      ⟨.always a.b1, .eventually (.always a.b2), .always (.eventually a.b3), .eventually a.b4⟩ := rfl

theorem until_rule :
    (translate (.until φ ψ)).get i = .until ((translate φ).get i) ((translate ψ).get i) := by
  cases i <;> rfl

theorem release_rule :
    let a := translate φ
    let b := translate ψ
    translate (.release φ ψ) =
      ⟨.release a.b1 b.b1,
       .or (.eventually a.b2) (.eventually (.always b.b2)),
       .or (.eventually a.b3) (.always (.eventually b.b3)),
       .or (.eventually a.b4) (.eventually b.b4)⟩ := rfl

end Rules

section Nested
variable (p q : α)

/-- Every output negates G p, including the positions where robust always produces FG, GF and F. -/
theorem neg_always (i : Bit) :
    (translate (.neg (.always (.atom p)))).get i = .not (.always (.atom p)) := by
  cases i <;> rfl

/-- Expected implication trees for (rG p) ⇒ (rG q), built solely from LTL constructors. -/
private def alwaysImp (p q : α) : Projections (Formula α) :=
  let a := Formula.atom p
  let b := Formula.atom q
  let d1 := Formula.implies (.always a) (.always b)
  let d2 := Formula.implies (.eventually (.always a)) (.eventually (.always b))
  let d3 := Formula.implies (.always (.eventually a)) (.always (.eventually b))
  let d4 := Formula.implies (.eventually a) (.eventually b)
  ⟨.and d1 (.and d2 (.and d3 d4)), .and d2 (.and d3 d4), .and d3 d4, d4⟩

/-- Historical regression: negation observes the complete first implication suffix. -/
theorem neg_imp_always (i : Bit) :
    (translate (.neg (.imp (.always (.atom p)) (.always (.atom q))))).get i =
      .not (alwaysImp p q).b1 := by
  cases i <;> rfl

/-- A second implication uses a different inner suffix in each of its four antecedents. -/
theorem nested_imp :
    let a := alwaysImp p q
    let d1 := Formula.implies a.b1 (.atom q)
    let d2 := Formula.implies a.b2 (.atom q)
    let d3 := Formula.implies a.b3 (.atom q)
    let d4 := Formula.implies a.b4 (.atom q)
    translate (.imp (.imp (.always (.atom p)) (.always (.atom q))) (.atom q)) =
      ⟨.and d1 (.and d2 (.and d3 d4)), .and d2 (.and d3 d4), .and d3 d4, d4⟩ := rfl

theorem always_next_always :
    let a := Formula.atom p
    translate (.always (.next (.always (.atom p)))) =
      ⟨.always (.next (.always a)),
       .eventually (.always (.next (.eventually (.always a)))),
       .always (.eventually (.next (.always (.eventually a)))),
       .eventually (.next (.eventually a))⟩ := rfl

/-- Both operands have four distinct trees. The next on the right also distinguishes their roles. -/
theorem release_always_next :
    let a := Formula.atom p
    let b := Formula.atom q
    translate (.release (.always (.atom p)) (.next (.always (.atom q)))) =
      ⟨.release (.always a) (.next (.always b)),
       .or (.eventually (.eventually (.always a)))
         (.eventually (.always (.next (.eventually (.always b))))),
       .or (.eventually (.always (.eventually a)))
         (.always (.eventually (.next (.always (.eventually b))))),
       .or (.eventually (.eventually a)) (.eventually (.next (.eventually b)))⟩ := rfl

end Nested

/-- Print the four Lasso trees using their native printer in projection order. -/
private def printTranslation (φ : RFormula String) : IO Unit := do
  let a := translate φ
  IO.println (String.intercalate " | " [a.b1.toString, a.b2.toString, a.b3.toString, a.b4.toString])

/-- info: □(p) | ◇(□(p)) | □(◇(p)) | ◇(p) -/
#guard_msgs in
#eval printTranslation (.always (.atom "p"))

/-- info: (p R q) | (◇(p) ∨ ◇(□(q))) | (◇(p) ∨ □(◇(q))) | (◇(p) ∨ ◇(q)) -/
#guard_msgs in
#eval printTranslation (.release (.atom "p") (.atom "q"))

end Evrostos.Tests.Translation
