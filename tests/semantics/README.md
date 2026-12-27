# Semantic and compiled-core tests

Run the reference semantics tests from the repository root with Python 3.10
or later. They use the standard library.

```sh
python3 -B -m unittest discover -s tests/semantics -p 'test_*.py' -v
```

Build the C++ tests using the [core build instructions](../../docs/core.md#build-and-test-locally).

## C++ unit tests

CMake verifies the GoogleTest 1.18.0 source archive against its pinned
SHA-256. CTest exposes individual core API tests under the `core.api.` prefix.
Use `-L unit` to run unit tests or `-R` to select a test by name.

```sh
ctest --test-dir build/core-debug -L unit --output-on-failure
ctest --test-dir build/core-debug -R 'core.api.TranslationSharing' --output-on-failure
```

For an offline build, supply an already extracted GoogleTest 1.18.0 source tree:

```sh
cmake -S . -B build/core-offline -DCMAKE_BUILD_TYPE=Debug \
  -DFETCHCONTENT_SOURCE_DIR_GOOGLETEST=/absolute/path/to/googletest-1.18.0
cmake --build build/core-offline --parallel
ctest --test-dir build/core-offline --output-on-failure
```

The local-source override bypasses downloading and archive checksum validation.

## What is checked

| Layer | Coverage |
| --- | --- |
| Algebra | All 25 implications, 125 residuation triples, negation, ordered bits |
| Temporal rules | Exhaustive two-position operand sequences and seeded longer lassos; C++ output matches all ten rule templates |
| Nested formulas | 32 trace fixtures; 80 seeded formulas evaluated on 3,200 lassos |
| Early termination | All 625 two-trace outer-implication value combinations |
| Historical reports | 37 transcribed values; historical/instructional formulas parse and translate |
| Parser | Acceptance, rejection, grouping, diagnostics, byte/nesting/node limits |
| C++ API | Ownership, immutable shared nodes, bounded DAG growth, reentrancy |
| Serialization | NuSMV/SPIN operator spellings, identifiers, output bounds, text-to-AST round trips |

`reference.py` evaluates rLTL from five-valued algebra and temporal limits,
independently of the translation rules. Its LTL evaluator uses Boolean
least/greatest fixed points. Both operate on lassos: finite prefixes followed
by nonempty, infinitely repeating cycles. These distinguish `FG` from `GF`
and test cycle wraparound.

`translation_rules.json` contains syntax-tree templates for the
[translation rules](../../docs/semantics.md#translation-rules). For nested
formulas, the tests compose templates and compare their values with direct
rLTL evaluation. `cpp_integration.py` uses `translation_test_driver` to read
the compiled translator’s syntax trees as JSON and evaluate them on the same traces.

The parser tests enumerate the 19,530 sequences of one to six binary
operators in each language. An independent precedence-climbing parser
checks the rLTL tree. Renaming its operators gives the expected ordinary
LTL tree. Each language accepts 10,046 sequences and rejects 9,484
containing ungrouped temporal chains.

The serialization tests parse each emitted NuSMV or SPIN formula and compare
its tree with the corresponding LTL root. Cases include historical formulas,
nested binary operators, and 100 seeded formulas. Core-only tests check
reserved words against a fixture. Backend builds also compare the fixture
with the NuSMV and SPIN lexers. [Serialization tests](../../docs/serialization.md#tests).

## Fixtures

JSON uses `schema_version: 1`. rLTL ASTs encode atoms as strings and operators as
`[operator, operand, ...]`. C++ tests parse `source` and compare the AST.
LTL templates use `!`, `&`, `|`, `->`, `X`, `F`, `G`, `U`, `R`, with
`a1` through `a4` and `b1` through `b4` as operand-bit placeholders.
Trace states list true atoms; all others are false. `expected` is the value at
position zero. The historical fixture supplies expected results for the
[original-model checks](../../docs/case-studies.md), including the model
override for the telephone manifest.

## Archived Java comparison

The optional differential suite compares the C++ parser and translator with
the archived Java sources, including both translation visitors. It also
compares results with direct rLTL evaluation over exhaustive and generated
lasso traces. The suite covers parser acceptance and grouping, implication
behavior, depth limits, and unsupported operators. It requires JDK 11 or later
and is disabled by default. Extract the archived source and run the suite with:

```sh
mkdir -p build/academic-reference
git archive 44aa61f4fdbca7f8dbeaccb7e227575ecb0aef79 modules/rltl2ltl/src \
  | tar -x -C build/academic-reference
cmake -S . -B build/core-java -DCMAKE_BUILD_TYPE=Debug \
  -DEVROSTOS_JAVA_REFERENCE_SOURCE_DIR="$PWD/build/academic-reference/modules/rltl2ltl/src" \
  -DEVROSTOS_ENABLE_JAVA_DIFFERENTIAL_TESTS=ON
cmake --build build/core-java --parallel
ctest --test-dir build/core-java --output-on-failure
```

The parser test compares the archived Java tree with the C++ tree and
checks C++ against the independent parser. It counts regrouped implications
and unparenthesized temporal chains separately. For each regrouped implication,
it checks that explicit parentheses reproduce the Java tree in C++.
The translation tests compare trees over the same interpretations. See
[rLTL translation semantics](../../docs/semantics.md#archived-java-comparison)
for the implication difference that motivates the comparison.

## Differential testing against Lean

Build the [Lean translator](../../formal/README.md) separately and pass its path to CMake to register the optional test.

```sh
(cd formal && lake --wfail build lean_translate && lake --wfail test)
cmake -S . -B build/lean-check -DBUILD_TESTING=ON -DCMAKE_BUILD_TYPE=Release \
  -DEVROSTOS_LEAN_TRANSLATOR="$PWD/formal/.lake/build/bin/lean_translate"
cmake --build build/lean-check --target translation_test_driver
ctest --test-dir build/lean-check -R core.lean_differential --output-on-failure
```

Rebuild the executable after changes to Lean. An empty `EVROSTOS_LEAN_TRANSLATOR` disables the comparison.
The Python harness uses the standard library and runs without a JVM or model checker.

For a CLI build with at least one backend, enable `BUILD_TESTING` and set
the same CMake path when configuring the [verification CLI](../../docs/verify.md).
Build all targets and run the translation tests. For a build in `build/verify`:

```sh
cmake --build build/verify --parallel
ctest --test-dir build/verify -L translation --output-on-failure
```

`core.lean_differential` compares the standalone translators.
`cli.lean_corpus` also exercises the production protocol and checks that
reconstruction preserves the C++ graph's sharing across all four roots.
The per-backend CLI tests cover default selection, worker reuse and failure
recovery, invalid replies, resource limits, and replayed counterexamples.
They run small models with the enabled checker.

### Exchange format

The private C++ driver accepts one valid source per line in `batch` mode and emits three JSON lines per source.

1. The parsed tree uses strings for atoms and prefix arrays for applications, for example `["=>",["rG","p"],"q"]`. Operator names follow the [source grammar](../../docs/semantics.md).
2. The LTL graph contains `ok`, `nodes` and four `roots` ordered from b1 to b4. Zero-based child indices precede their parent. An atom has `op` equal to `atom` and a string field `atom`. Unary nodes (`!`, `X`, `F`, `G`) have a `left` index. Binary nodes (`&`, `|`, `->`, `U`, `R`) also have a `right` index.
3. A triple gives elapsed nanoseconds for parsing, translation and output, including the parsed tree.

`lean_translate` accepts one prefix tree per line and emits one LTL graph per tree.
`--timing` appends the timing triple on a separate line. Parsing here includes JSON decoding and constructing the rLTL tree. Malformed input ends the process with an error. The bridge assumes trusted test inputs. It accepts arbitrary string atoms.

### Comparison and measurements

The test parser in `source_parser.py` uses precedence climbing independently of the C++ operator stack. Lean receives the expected tree from a generator, fixture or this parser. Each comparison interns both graphs in one table keyed by operator, atom and ordered child identities. Equal root IDs mean equal unfolded trees, regardless of node numbering or sharing.

The corpus has 5,267 records (21,068 ordered projections). Repeated formulas
retain their model and regression context.

| Inputs | Records |
| --- | ---: |
| All trees over two atoms through five syntax nodes | 3,262 |
| Nested formulas with 6–18 operators along a branch, seed 3491216 | 1,000 |
| Rule, parser, trace, serialization and boundary regressions | 783 |
| Case-study model–formula pairs, translation only | 200 |
| Left and right implication chains through 254 implications | 22 |

Fault injection changes individual projections, drops an implication suffix
and swaps operands. These controls check that the comparator detects structural
changes and that the lasso evaluator can exhibit semantic differences.
Finite comparisons provide evidence for C++ agreement with the
[proved Lean translation](../../formal/README.md#translation-correctness).

The test logs each structural discrepancy with its source, both graphs and any distinguishing ultimately periodic word. Any structural discrepancy fails the test. Agreement on bounded words establishes equivalence only for the exhaustively covered propositional case with at most two atoms. Other unresolved differences remain inconclusive.

To record timings and save both inputs for separate peak-memory measurements, run

```sh
python3 -B tests/semantics/lean_differential.py \
  build/lean-check/tests/translation_test_driver formal/.lake/build/bin/lean_translate \
  --benchmark build/lean-check/bench
```

The harness reports median empty-process time over 11 launches, elapsed batch time including pipe transfers, Python encoding and decoding time, and node counts. On macOS, use `/usr/bin/time -l` with the C++ driver in `batch` mode reading `sources.txt` or the Lean executable with `--timing` reading `trees.jsonl`. Redirect stdout to `/dev/null` for both.
