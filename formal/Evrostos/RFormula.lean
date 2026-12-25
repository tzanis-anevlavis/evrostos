-- SPDX-License-Identifier: GPL-3.0-or-later
namespace Evrostos
universe u

/-- Full rLTL syntax over atomic propositions of type α (Section 3, Definition 6). -/
inductive RFormula (α : Type u) where
  | atom (a : α)
  | neg (φ : RFormula α)
  | conj (φ ψ : RFormula α)
  | disj (φ ψ : RFormula α)
  | imp (φ ψ : RFormula α)
  | next (φ : RFormula α)
  | eventually (φ : RFormula α)
  | always (φ : RFormula α)
  | until (φ ψ : RFormula α)
  | release (φ ψ : RFormula α)
  deriving Repr, DecidableEq

end Evrostos
