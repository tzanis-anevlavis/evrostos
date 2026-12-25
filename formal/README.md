# rLTL word semantics and LTL translation

The standalone Lean package defines rLTL on infinite words and translates each rLTL formula into four LTL formulas. The word semantics follows Section 3, Definition 8. The translator implements Section 4, Table 2. [Anevlavis et al., *Being Correct Is Not Enough*](https://doi.org/10.1145/3491216)

## Build and test

Install [Elan](https://lean-lang.org/install/) and Git, then run the following from the repository root.

```sh
cd formal
lake --wfail build
lake --wfail build lean_translate
lake --wfail test
```

Elan selects Lean 4.35.0 from `lean-toolchain`. Lake fetches Lasso and its
transitive dependencies Lentil, Batteries and Aesop at the revisions in
[`lake-manifest.json`](lake-manifest.json). To reproduce the proofs from a
clean package build, run `lake clean evrostos` before the build commands.
The library and proof tests can run without compiling the executable.

The optional executable built by `lake --wfail build lean_translate` calls `Evrostos.translate` on JSON syntax trees. Its graph writer uses Lean's pointer map to visit shared nodes once. The executable is separate from the proof library and axiom audit. See the [exchange format and differential tests](../tests/semantics/README.md#differential-testing-against-lean).

## Mathematical architecture

| Module | Contents |
| --- | --- |
| `Evrostos.Projections` | One component per rLTL projection, ordered from strongest to weakest. `combinePointwise` applies a binary function to corresponding components. |
| `Evrostos.Value` | The truth chain, ordered bit projections, robust implication and negation, and extrema of indexed families. |
| `Evrostos.Word` | Words of type `Nat → α → Prop` and their suffixes. |
| `Evrostos.RFormula` | The ten constructors of rLTL syntax over atoms of type `α`. |
| `Evrostos.Semantics` | Valuation on a word, robust always aggregation and bit projection theorems. |
| `Evrostos.Translate` | Executable translation from `RFormula α` to `Projections (Lasso.Formula α)`. |
| `Evrostos.TemporalLemmas` | Offset and threshold quantifiers, and the strict-prefix release identities on predicates. |
| `Evrostos.Correctness` | Equivalence of each robust bit with satisfaction of its LTL translation. |
| `Tests.Semantics` | Proofs on infinite words covering robust always, nested implication and strict-prefix until and release. |
| `Tests.Translation` | Equalities for all ten translation rules, nested regressions and executable printing examples. |
| `Tests.Correctness` | LTL satisfaction consequences of the word regression proofs. |

Import `Evrostos` for both interfaces. The word semantics imports only local modules and Lean core. For an infinite sequence of robust values, `alwaysAggregate` takes the infimum, limit inferior, limit superior and supremum of bits 1 through 4, respectively. The predicate `alwaysBitHolds` describes when each resulting bit is true. Reconstructing the value uses classical logic because these conditions quantify over an infinite word.

Robust always aggregates the operand’s values on successive suffixes. Robust release aggregates a different sequence. At position `j`, it joins the right operand’s current value with the supremum of the left operand’s values strictly before `j`. For robust until, the value at a witness `j` is the meet of the right operand there and the infimum of the left operand over the same strict prefix. Until takes the supremum over witnesses.

The translator imports Lasso's LTL syntax and constructs a tree for each bit. For example, translating robust always on `p` yields `G p`, `F G p`, `G F p` and `F p`, in that order. Select one tree with `(translate φ).get i`.

## Translation correctness

For every rLTL formula `φ`, infinite word `w` and bit `i`, `translate_correct` proves

```lean
(value φ w).bit i = true ↔ Lasso.Formula.directSatisfies w ((translate φ).get i)
```

The theorem applies to arbitrary atom types and unrestricted nesting. To prove satisfaction from a robust valuation, use `(translate_correct φ w i).mp`. The reverse direction is `.mpr`. The corollary `translated_projections_mono` transfers satisfaction from a stronger bit to each weaker bit. The theorem `translate_correct_normalized` gives the same equivalence for Lasso’s negation-normal-form satisfaction interface.

The [proof](Evrostos/Correctness.lean) proceeds by induction on the source
formula, generalizing over the word and projection. Implication uses the
order on bits to derive the suffix of Boolean implications. Release uses
[strict-prefix identities](Evrostos/TemporalLemmas.lean) to derive the
weaker projections. The source semantics imports neither the translator
nor Lasso. The translator imports Lasso syntax and no valuation definitions.

The proof concerns syntax trees and word satisfaction. The executable,
parser, exchange protocol, C++ reconstruction and backend checks remain
outside its scope.

The test target audits the transitive axioms of Evrostos declarations against `propext`, `Classical.choice` and `Quot.sound`. It also checks that `translate`, `Projections.get` and the translation regression theorems are axiom-free.

## CLI protocol

The CLI launches `lean_translate --protocol-v1` with a private channel.
Each line contains one JSON value. One request is outstanding at a time.

| Direction | Record |
| --- | --- |
| Request | `[1, sequence, tree]` |
| Response | `[1, sequence, "evrostos-lean/1", graph]` |

Sequence numbers start at 1 for each process. The tree and graph follow
the [differential test format](../tests/semantics/README.md#exchange-format).
The four roots have fixed positions b1 through b4. The receiver checks
the envelope, key uniqueness, graph shape, operator arity, source alphabet,
child-first indices and reachability. The protocol cannot detect a peer
that returns well-formed trees with different semantics.

The C++ parser enforces its [input limits](../docs/core.md) before encoding.
Requests are limited to 4 MiB. For a source of N syntax nodes and B bytes,
the receiver permits up to 12N wire nodes, the maximum contribution per
constructor (release), and at most min(64 MiB, 4096 + 128 × 12N + B) bytes
including framing. Graph depth is limited to four times the parser depth
because implication introduces up to four levels. The existing LTL node budget
applies after structural interning. Backend text expansion remains subject
to the serializer's separate limit.

The CLI uses a [configured executable](../docs/verify.md#choose-the-translator).
The default and `--timing` modes use the line-based test interface without
the version and sequence envelope.
