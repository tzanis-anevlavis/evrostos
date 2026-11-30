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

The test compares parser behavior and translations across traces. See
[rLTL translation semantics](../../docs/semantics.md#archived-java-comparison)
for the implication difference that motivates the comparison.
