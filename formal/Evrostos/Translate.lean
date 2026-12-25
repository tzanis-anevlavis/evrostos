-- SPDX-License-Identifier: GPL-3.0-or-later
import Evrostos.Projections
import Evrostos.RFormula
import Lasso.LTL.Syntax

namespace Evrostos
open Lasso (Formula)
universe u
variable {α : Type u}

/-- Translate a full rLTL formula into the four LTL trees of Section 4, Table 2. -/
def translate : RFormula α → Projections (Formula α)
  | .atom p =>
    let a := Formula.atom p
    ⟨a, a, a, a⟩
  | .neg φ =>
    -- Robust negation tests only the strongest bit.
    let n := Formula.not (translate φ).b1
    ⟨n, n, n, n⟩
  | .conj φ ψ => (translate φ).combinePointwise (translate ψ) .and
  | .disj φ ψ => (translate φ).combinePointwise (translate ψ) .or
  | .imp φ ψ =>
    let a := translate φ
    let b := translate ψ
    -- Each stronger bit conjoins its implication with the entire weaker suffix.
    let c4 := Formula.implies a.b4 b.b4
    let c3 := Formula.and (.implies a.b3 b.b3) c4
    let c2 := Formula.and (.implies a.b2 b.b2) c3
    let c1 := Formula.and (.implies a.b1 b.b1) c2
    ⟨c1, c2, c3, c4⟩
  | .next φ => (translate φ).map .next
  | .eventually φ => (translate φ).map .eventually
  | .always φ =>
    let a := translate φ
    ⟨.always a.b1, .eventually (.always a.b2), .always (.eventually a.b3), .eventually a.b4⟩
  | .until φ ψ => (translate φ).combinePointwise (translate ψ) .until
  | .release φ ψ =>
    let a := translate φ
    let b := translate ψ
    ⟨.release a.b1 b.b1,
     .or (.eventually a.b2) (.eventually (.always b.b2)),
     .or (.eventually a.b3) (.always (.eventually b.b3)),
     .or (.eventually a.b4) (.eventually b.b4)⟩

end Evrostos
