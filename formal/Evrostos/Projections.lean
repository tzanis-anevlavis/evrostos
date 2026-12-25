-- SPDX-License-Identifier: GPL-3.0-or-later
namespace Evrostos
universe u v w

/-- Projection indices run from strongest to weakest. -/
inductive Bit where
  | b1 | b2 | b3 | b4
  deriving DecidableEq, Repr

/-- One component for each rLTL projection, from the strongest (b1) to the weakest (b4). -/
structure Projections (β : Type u) where
  b1 : β
  b2 : β
  b3 : β
  b4 : β

namespace Projections
variable {β : Type u} {γ : Type v} {δ : Type w}

def get (a : Projections β) : Bit → β
  | .b1 => a.b1
  | .b2 => a.b2
  | .b3 => a.b3
  | .b4 => a.b4

def map (a : Projections β) (f : β → γ) : Projections γ :=
  ⟨f a.b1, f a.b2, f a.b3, f a.b4⟩

/-- Apply a binary function to corresponding projections of two records. -/
def combinePointwise (a : Projections β) (b : Projections γ) (f : β → γ → δ) : Projections δ :=
  ⟨f a.b1 b.b1, f a.b2 b.b2, f a.b3 b.b3, f a.b4 b.b4⟩

end Projections
end Evrostos
