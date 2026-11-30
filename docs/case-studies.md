# Case-study verification

The case-study suite runs the verification CLI on 200 model–formula pairs
across 15 original models. Archived reports supply the expected values for
197 pairs. The three instructional examples use values established with the
pinned checkers. The [verification record](case-study-resolution.md) lists
the exact results and unresolved bits.

| Family | Models | Formulas per model | Reference |
| --- | --- | --- | --- |
| HSCC19 motivating example | NuSMV motivating example | 1 | Archived value `0001`, counterexample for `b3` |
| Instructional examples | SPIN train, NuSMV PCI bus | 2, 1 | Train `1111`, `0000` (`b4`). PCI `0011` (`b2`) |
| HSCC19 AAC | Original and abstract NuSMV models | 12 each | Separate reports for the same formula list |
| HSCC19 telephone | NuSMV telephone model | 9 | Telephone rLTL report |
| WBS | NuSMV left-pedal misread fault | 3 | Archived values `0111`, `0011`, `0011`; violated bits `b1`, `b2`, `b2` |
| RERS | SPIN 2016 problems 101–105, 2017 problems 101–102, 2019 problem 101 | 20 each | Numbered formulas and verdicts in each problem's report |

On the train model, `rG p => rF q` holds at all four bits. For
`rG rF (q & r)`, the weakest bit requires at least one state in which
train 0 has crossed and train 1 is stopped. The replay shows an infinite
execution that avoids this combination.

The telephone manifest names the AAC model. The check selects `telephone.smv`,
which defines the telephone propositions (for example `tt1`, `d12`, and `td2`).
The [replication guide](../case_studies/HSCC19/replication_instructions_rLTL.pdf)
selects `telephone.smv` for Section 5 of the paper. The WBS fault-free model
contains embedded LTL properties. The archived rLTL manifest names the faulted model
and uses Boolean definitions supplied there. The HSCC19 LTL timing comparisons
and the RERS competition property files are separate from these rLTL inputs.
The RERS 2016/105, 2017/102, and 2019/101 manifests request bitstate hashing.
The C++ SPIN adapter requires exhaustive search to establish that a bit holds.

## Using an academic manifest

| Academic input or output | C++ CLI |
| --- | --- |
| `Model checker:` and `Model name:` | Pass `--backend spin --model FILE.pml` or `--backend nusmv --model FILE.smv`. |
| Numbered `rLTLspecs:` section | Copy the formulas in order, one per line, to a text file and pass `--formula-list FILE.txt`. Omit the section header and count. Use `--formula '...'` for a single formula. |
| `flags:` | Select the supported [backend stage and arguments](verify.md#native-checker-arguments). The adapter controls property selection, search mode and replay. |
| Academic text report | `--output PATH` names the JSON report. A replayed witness also appears in the [plain-text companion](verify.md#plain-text-counterexamples). An inconclusive result includes the possible values and checker diagnostics. |

The runner below reads the archived manifests directly. It applies the
recorded model overrides and uses the CLI's default checker arguments.

## Run on macOS

Build the [CLI with both pinned checkers](verify.md). Run the motivating
example and train model from the repository root:

```sh
python3 tests/case_studies.py build/verify/bin/evrostos \
  --case motivating-example --case train --output-dir build/case-studies
```

Omit `--case` to run all 15 models. Each run creates
a directory containing the formula lists, CLI reports, and available traces.

```sh
python3 tests/case_studies.py build/verify/bin/evrostos --output-dir build/case-studies
```

Each bit has the CLI default of 300 seconds. Use `--timeout-s N` to change it.
The regular CTest
suite runs train and RERS 2016/101 with SPIN, and the motivating example
and WBS with NuSMV.

## Comparing results

The runner matches each formula to its number and text in the archived report
before comparing values. An exact value requires the adjacent bit outcomes.
For example, `0011` requires an exhaustive proof of `b3` and a replayed
violation of `b2`. At the extremes, a proof of `b1` establishes `1111`, and
a violation of `b4` establishes `0000`. For every violation, the runner also
checks that the numbered trace in `counterexamples.txt` matches the JSON report.

The runner exits successfully when every selected formula has its expected
exact value. For an inconclusive formula it reports the unresolved bits and
their checker diagnostics, even if the expected value lies in the remaining
set. The [baseline results](case-study-results.md) use default checker
arguments. The [verification record](case-study-resolution.md) includes
larger searches and selected-bit proofs on the same models.
