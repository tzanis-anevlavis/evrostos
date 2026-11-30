# Legacy semantic audit

This audit compares the Java translator and patched checker interfaces at
revision `44aa61f4fdbca7f8dbeaccb7e227575ecb0aef79` with the C++ implementation.
The main semantic difference is implication. It matters when interpreting
formulas outside the efficient fragment. The [case-study results](case-study-resolution.md)
compare the reported values on the original models.

## Operator audit

[`evrostosSource.cpp`](https://github.com/janis10/evrostos/blob/44aa61f4fdbca7f8dbeaccb7e227575ecb0aef79/modules/evrostosSource.cpp) uses the default
[`RLTL2LTLVisitor`](https://github.com/janis10/evrostos/blob/44aa61f4fdbca7f8dbeaccb7e227575ecb0aef79/modules/rltl2ltl/src/org/mpi_sws/rltl/visitors/RLTL2LTLVisitor.java),
not the [`OptimizedRLTL2LTLVisitor`](https://github.com/janis10/evrostos/blob/44aa61f4fdbca7f8dbeaccb7e227575ecb0aef79/modules/rltl2ltl/src/org/mpi_sws/rltl/visitors/OptimizedRLTL2LTLVisitor.java)
selected by `-O`. Here, GR-free means containing neither `rG` nor `rR`.

| Operator | Default visitor | `-O` visitor | C++ translation |
| --- | --- | --- | --- |
| Atom | Replicated four times | Same | Same |
| `&`, `\|` | Pointwise | Same | Same |
| `!` | Replicates negation of first bit | Negates conjunction of bits unless GR-free | Negation of the first bit, replicated four times |
| `=>` | Pointwise | Compares operand values unless both are GR-free | Suffix conjunctions for all formulas |
| `rX`, `rF` | Pointwise | Same | Same |
| `rG` | `G`, `FG`, `GF`, `F` | Same; marks operand non-GR-free | Same as default |
| `rU` | Pointwise ordinary until | Throws `UnsupportedOperationException` | Same as default |
| `rR` | Four-bit release rule | Throws `UnsupportedOperationException` | Four-bit release rule |

Except for implication, the default rules match [rLTL semantics](semantics.md)
when given correct operand bits. Incorrect implication bits can therefore spoil
an otherwise correct enclosing rule.

The optimized visitor uses `D -> Bi`, with `D = OR_k(Ak & !Bk)`. For legal
ordered vectors, `D` means `A > B`: the result is `1111` if false and `B` if
true, implementing robust implication. The `-O` visitor rejects until and release,
including uses in the case studies; its supported operator set is smaller than
the default visitor's.

## Implication: unenforced preconditions

Pointwise implication gives semantic bits in the core efficient fragment. The
extended fragment also allows an unrestricted outermost implication: its raw
queries recover the correct result through weakest-to-strongest checking, but
need not represent semantic bits. See [the conditions and derivation](semantics.md#implication-optimizations).
Neither parser nor wrapper enforces these restrictions, so accepted syntax
exceeds the fragment on which correctness is guaranteed.

The restrictions are sufficient, not necessary. For example,
`!((rG p) => (rG p))` lies outside the fragment yet translates correctly on every
trace: each inner query `Ai -> Ai` is true, and negation returns `0000`.

For a counterexample, let a trace start with neither `p` nor `q`, then have `p`
forever and never `q`. Thus `rG p = 0111` and `rG q = 0000`. Section 4, Remark 1
of the [paper](https://doi.org/10.1145/3491216), pages 8:18-8:19, uses this trace
to distinguish robust implication from first-bit implication. Nesting it exposes
the translation error:

| Formula | rLTL value | Default Java output on this trace |
| --- | --- | --- |
| `(rG p) => (rG q)` | `0000` | Raw query vector `1000` |
| `!((rG p) => (rG q))` | `1111` | `0000` |
| `((rG p) => (rG q)) => q` | `1111` | `0111` |

For a model with this single execution, wrapper scheduling recovers `0000` in
the first row by stopping at the false fourth query. It cannot repair nesting:
negation reads the wrong first bit of `1000`, yielding `0000`; the third formula
applies pointwise implication to `1000` and `0000`, yielding `0111`.

Differential tests assert these values using both Java visitors, C++, and direct
rLTL evaluation. The optimized visitor and C++ agree with rLTL in all three
cases. Wrapper scheduling is simulated; the wrapper is not executed.

## Parser and I/O boundaries

The [JavaCC grammar](https://github.com/janis10/evrostos/blob/44aa61f4fdbca7f8dbeaccb7e227575ecb0aef79/modules/rltl2ltl/src/org/mpi_sws/rltl/parser/LTLParser.jj)
accepts uppercase letters in identifiers and rejects numeric truth constants. Implication binds more tightly than conjunction, and chains associate
left. Tests compare accepted ASTs and rejected inputs between Java and C++.
C++ returns `depth_limit` above its nesting/AST-height bound; Java accepts the
tested over-bound inputs.

[`startupRoutine`](https://github.com/janis10/evrostos/blob/44aa61f4fdbca7f8dbeaccb7e227575ecb0aef79/modules/routines.cpp) reads the manifest filename from
standard input. Model paths are relative to the working directory.

The wrapper uses shell commands and fixed files (`rLTLinput.txt`, `LTLoutput.txt`,
`tempmodel.*`, `bitvalue.txt`, `pan`) without validating translator exit status
or four-line output. `checkbit` treats missing/malformed responses as false,
conflating failures with counterexamples. Global character replacement for SPIN
can corrupt identifiers containing `G`, `F`, or `R`. NuSMV queries start at
property index zero, assuming no properties already exist in the model.

Checker communication depends on patches in
[`ltl.c`](https://github.com/janis10/evrostos/blob/44aa61f4fdbca7f8dbeaccb7e227575ecb0aef79/modules/NuSMV-2.6.0/NuSMV/code/nusmv/core/ltl/ltl.c) and
[`pangen1.h`](https://github.com/janis10/evrostos/blob/44aa61f4fdbca7f8dbeaccb7e227575ecb0aef79/modules/Spin/Src/pangen1.h), not a supported upstream protocol.
The SPIN patch exports the error count. The wrapper interprets zero as a
true bit, including when a depth bound has cut off the search. `modules/ltl_mc`
is an older harness; the application uses `modules/evrostosSource.cpp`.

## Historical corpus

[`historical_cases.json`](../tests/semantics/historical_cases.json) records 37
reported values across AAC original (12), AAC abstract (12), telephone (9),
motivating example (1), and WBS (3). Tests check their transcription, formula
order, and file references without running model checkers.

- AAC abstract reuses the AAC formulas with an explicit abstract-model override.
- The telephone manifest incorrectly names `aac_original.smv`. The replay uses
  `telephone.smv`, which defines the propositions in the formula list.
- Older motivating-example reports contain suffix-conjoined implication strings;
  WBS uses pointwise queries. Use reported truth values for regression checks;
  translation strings, parentheses, formatting, dialect, timings, and generic
  `model.smv` labels vary between reports.
- The instructional models have no archived reports. The end-to-end suite
  also reads all 160 RERS entries directly from their reports.

## Executable validation record

The October 2026 comparisons used macOS arm64, AppleClang 21.0.0, Python
3.14.6, GoogleTest 1.18.0, and Corretto JDK 11.0.32.1. Debug, Release, and
ASan/UBSan builds passed. Two independent runs used the archived Java sources
and a compiled JAR with SHA-256
`532511d48e2545ecec56b575351a3cb57e58e4cc350b191c66cad899e4d5be19`.
Both produced the following results.

- 1,520 parser cases: 787 accepted with identical ASTs and 733 rejected by both
  parsers; 18 additional depth-boundary cases.
- 587 generated/systematic semantic formula cases and 28 historical/instructional
  occurrences: 125,223 formula/trace comparisons with direct rLTL evaluation.
  Formula counts include repeated occurrences across cases.
- 114,656 default-Java four-bit comparisons, 56,406 optimized-Java comparisons,
  and 8,551 outer-implication scheduling comparisons. These overlap the oracle
  comparisons and are non-additive.
- All 25 implication operand pairs and all 625 two-execution combinations,
  three implication-divergence witnesses, and eight detected translation mutations.
- 77 Java command-line invocations, including default/optimized translation,
  malformed-input handling, unsupported operators, stdin/stdout, and file paths
  containing spaces; archive runs used the manifest entry point.

The compiled C++ translator agreed with direct rLTL evaluation on this corpus.

## Java differential tests

The optional differential suite uses JDK 11+ and the audited Java sources.
Extract them from local Git history into the build directory:

```sh
mkdir -p build/academic-reference
git archive 44aa61f4fdbca7f8dbeaccb7e227575ecb0aef79 modules/rltl2ltl/src | tar -x -C build/academic-reference
cmake -S . -B build/core-java -DCMAKE_BUILD_TYPE=Debug \
  -DEVROSTOS_JAVA_REFERENCE_SOURCE_DIR="$PWD/build/academic-reference/modules/rltl2ltl/src" \
  -DEVROSTOS_ENABLE_JAVA_DIFFERENTIAL_TESTS=ON
cmake --build build/core-java --parallel
ctest --test-dir build/core-java --output-on-failure
```

CMake compiles the archived sources and their generated parser under
`build/core-java`. The comparison defaults to `OFF`.

To override JDK discovery, pass
`-DJava_JAVA_EXECUTABLE=/path/to/jdk/bin/java` and
`-DJava_JAVAC_EXECUTABLE=/path/to/jdk/bin/javac` to CMake.

`-DEVROSTOS_JAVA_REFERENCE_JAR=/absolute/path/to/rltl2ltl.jar` adds a separate
run against an archive alongside the source run, each with its own classpath.
`ctest --test-dir build/core-java -V -L java`
shows the JVM version, reference path, SHA-256 (archive or class tree), and counters.

The comparison suite checks parser acceptance and grouping, both translation
visitors, and the translator’s command-line interface. The default visitor
is compared bit by bit when every implication antecedent is free of `rG`
and `rR`. An unrestricted outermost implication with guarded operands is
compared by its scheduled result. The optimized visitor is compared on
formulas without `rU` or `rR`. The suite also exercises the
[known implication differences](#implication-unenforced-preconditions),
parser depth limits, and unsupported operators.

For formulas with up to two atoms, the suite checks all valuations and loop
entries on lassos of one to three positions, plus 24 seeded lassos of four
to twelve positions. This gives 252 traces for a two-atom formula. Larger
historical alphabets use constant, singleton, alternating, and seeded traces.
C++ results are compared with direct rLTL evaluation at every position.
