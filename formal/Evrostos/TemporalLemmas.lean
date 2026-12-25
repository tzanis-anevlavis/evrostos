-- SPDX-License-Identifier: GPL-3.0-or-later
/-! Temporal conditions on predicates over natural-number positions. -/
namespace Evrostos.Temporal

/-- Offsets from k range over precisely the positions at or after k. -/
theorem forall_offset_iff (P : Nat → Prop) (k : Nat) :
    (∀ d, P (k + d)) ↔ ∀ j ≥ k, P j := by
  constructor
  · intro allOffsets j hj
    obtain ⟨d, rfl⟩ := Nat.exists_eq_add_of_le hj
    exact allOffsets d
  · intro allPositions d
    exact allPositions (k + d) (Nat.le_add_right k d)

theorem exists_offset_iff (P : Nat → Prop) (k : Nat) :
    (∃ d, P (k + d)) ↔ ∃ j ≥ k, P j := by
  constructor
  · rintro ⟨d, hd⟩
    exact ⟨k + d, Nat.le_add_right k d, hd⟩
  · rintro ⟨j, hj, hP⟩
    obtain ⟨d, rfl⟩ := Nat.exists_eq_add_of_le hj
    exact ⟨d, hP⟩

/-- At position j, B holds now or A held strictly earlier. -/
def releaseCondition (A B : Nat → Prop) (j : Nat) : Prop :=
  B j ∨ ∃ h < j, A h

variable (A B : Nat → Prop)

/-- An occurrence of A at h covers every position starting at h + 1. -/
theorem releaseCondition_after {h : Nat} (occurs : A h) :
    ∀ j ≥ h + 1, releaseCondition A B j :=
  fun _ hj => Or.inr ⟨h, hj, occurs⟩

/-- If A never occurs, the release condition reduces to B at every position. -/
theorem releaseCondition_of_never (never : ¬ ∃ h, A h) (j : Nat) :
    releaseCondition A B j ↔ B j := by
  constructor
  · rintro (right | ⟨h, _, left⟩)
    · exact right
    · exact (never ⟨h, left⟩).elim
  · exact Or.inl

/-- FG Q ↔ F A ∨ FG B for the strict-prefix release condition Q. -/
theorem eventually_always_release :
    (∃ k, ∀ j ≥ k, releaseCondition A B j) ↔
      (∃ h, A h) ∨ ∃ k, ∀ j ≥ k, B j := by
  by_cases occurs : ∃ h, A h
  · obtain ⟨h, left⟩ := occurs
    exact iff_of_true ⟨h + 1, releaseCondition_after A B left⟩ (Or.inl ⟨h, left⟩)
  · simp only [releaseCondition_of_never A B occurs, occurs, false_or]

/-- GF Q ↔ F A ∨ GF B. Every requested threshold meets the tail after a left witness. -/
theorem always_eventually_release :
    (∀ k, ∃ j ≥ k, releaseCondition A B j) ↔
      (∃ h, A h) ∨ ∀ k, ∃ j ≥ k, B j := by
  by_cases occurs : ∃ h, A h
  · obtain ⟨h, left⟩ := occurs
    apply iff_of_true _ (Or.inl ⟨h, left⟩)
    intro k
    exact ⟨max k (h + 1), Nat.le_max_left ..,
      releaseCondition_after A B left _ (Nat.le_max_right ..)⟩
  · simp only [releaseCondition_of_never A B occurs, occurs, false_or]

/-- F Q ↔ F A ∨ F B. A left witness at h gives a witness for Q at h + 1. -/
theorem eventually_release :
    (∃ j, releaseCondition A B j) ↔ (∃ h, A h) ∨ ∃ j, B j := by
  constructor
  · rintro ⟨j, right | ⟨h, _, left⟩⟩
    · exact Or.inr ⟨j, right⟩
    · exact Or.inl ⟨h, left⟩
  · rintro (⟨h, left⟩ | ⟨j, right⟩)
    · exact ⟨h + 1, releaseCondition_after A B left _ (Nat.le_refl _)⟩
    · exact ⟨j, Or.inl right⟩

end Evrostos.Temporal
