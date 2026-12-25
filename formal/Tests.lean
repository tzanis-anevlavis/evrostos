-- SPDX-License-Identifier: GPL-3.0-or-later
import Tests.Correctness
import Tests.Translation
import Lean

/-! Audit declarations in the foundations, translator, correctness proofs and regression suites. -/
open Lean in
run_cmd
  let allowed := [`propext, `Classical.choice, `Quot.sound]
  let mut checked : Nat := 0
  let mut axiomFree : Nat := 0
  for (name, info) in (← getEnv).constants.toList do
    let userName := privateToUserName name
    if Name.isPrefixOf `Evrostos userName then
      let used ← collectAxioms name
      let extra := used.filter fun ax => !allowed.contains ax
      unless extra.isEmpty do
        throwError "{name} depends on unreviewed axioms: {extra}"
      -- Tree construction and the equations specifying its output use only reduction.
      if name == ``Evrostos.translate || name == ``Evrostos.Projections.get ||
          (Name.isPrefixOf `Evrostos.Tests.Translation userName && (info matches .thmInfo _)) then
        unless used.isEmpty do
          throwError "{name} depends on axioms: {used}"
        axiomFree := axiomFree + 1
      checked := checked + 1
  if checked == 0 then
    throwError "no Evrostos declarations found"
  logInfo m!"Checked the axioms of {checked} Evrostos declarations. Required {axiomFree} to be axiom-free."

#print axioms Evrostos.Value.bit_imp
#print axioms Evrostos.OrderedCuts.bit_value
#print axioms Evrostos.Value.le_infimum_iff
#print axioms Evrostos.Value.supremum_le_iff
#print axioms Evrostos.alwaysBitHolds_mono
#print axioms Evrostos.bit_until
#print axioms Evrostos.bit_release
#print axioms Evrostos.Tests.nested_implication
#print axioms Evrostos.Tests.release_at
#print axioms Evrostos.translate
#print axioms Evrostos.Tests.Translation.nested_imp
#print axioms Evrostos.translate_correct
#print axioms Evrostos.translated_projections_mono
#print axioms Evrostos.translate_correct_normalized
