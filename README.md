# Evrostos: The rLTL Verifier

This is **_Evrostos_**, a tool that **E**fficiently **V**erifies **RO**bu**ST**ness **O**f **S**pecifications!

Evrostos is a model-checking tool for Robust Linear-time Temporal Logic (rLTL).
The logic rLTL was crafted to embed a notion of _robustness_ into LTL.
The main advantages of rLTL are:
1. it expresses robustness in _reactive specifications_ inspired by control theory where
"small" violations of the assumption should lead to, at most, "small" violations of the guarantee; and
2. as a 5-valued logic, it provides insight to the degree that a specifications is violated, e.g.,
finitely many times, infinitely many times, or at every step.

Evrostos works off-the-shelf with the LTL model-checker of your preference to effortlessly
bridge the gap between LTL and rLTL model-checking (currently NuSMV and SPIN are supported).
One has to only rewrite a classical LTL formula into its rLTL counterpart, which is simply obtained
by replacing the temporal operators with their robust counterparts, e.g., the always operator `G`
with the robust always operator `rG`.

## Build and verify on macOS

The CLI uses the C++20 library and at least one pinned checker. For a SPIN
build, install a C and C++ compiler, CMake 3.20+, and Bison. Then run this
example from the repository root:

```sh
cmake -S . -B build/verify -DEVROSTOS_ENABLE_SPIN=ON -DBUILD_TESTING=OFF
cmake --build build/verify --target evrostos_cli --parallel
build/verify/bin/evrostos verify --backend spin \
  --model case_studies/instructional_example/train.pml --formula 'rG rF (q & r)' \
  --output build/verify/train.json
```

This example returns `0000`. The JSON report records the violated bit, and
`build/verify/train.json.counterexamples.txt` contains the replayed trace.
One can verify multiple formulas on the same model with `--formula-list` with
a text file (one formula per line) or a JSON array of strings. Define Boolean
propositions in the model. For example, a NuSMV `DEFINE q := (p = 5);` lets a
formula refer to the integer comparison as `q`.

See the [CLI guide](docs/verify.md) for a combined build, runtime arguments,
and the report format. The backend guides cover [NuSMV 2.7.1](docs/nusmv.md)
and [SPIN 6.5.2](docs/spin.md).

## Verified translation in Lean

Evrostos translates one rLTL formula into four LTL formulas. For example,
`rG p` gives `G p`, `F G p`, `G F p` and `F p`. The
[Lean proof](formal/README.md#translation-correctness) establishes that on
every infinite word, each formula holds exactly when the corresponding bit
of the five-valued rLTL result is true.

**C++ is the default translator**, even when Lean is installed. To run the
same train example with Lean, install [Elan](https://lean-lang.org/install/)
and Git, then use the SPIN build above.

```sh
(cd formal && lake --wfail build lean_translate)
export EVROSTOS_LEAN_TRANSLATOR="$PWD/formal/.lake/build/bin/lean_translate"
build/verify/bin/evrostos verify --translator lean --backend spin \
  --model case_studies/instructional_example/train.pml --formula 'rG rF (q & r)' \
  --output build/verify/train-lean.json
```

This also returns `0000`. Both translators use the C++ parser and the same
[verification pipeline](docs/verification.md). The proof covers the Lean
translation on words. [Differential tests](tests/semantics/README.md#differential-testing-against-lean)
compare the C++ and Lean outputs on a finite corpus.

## Library and guides

 - The [rLTL grammar and semantics](docs/semantics.md) define the operators and
truth values.

 - The [C++ API](docs/core.md) provides translation into four LTL syntax trees,
[serialization](docs/serialization.md), and [verification](docs/verification.md).

 - The [test guide](tests/semantics/README.md) covers core-only builds
and the independent semantic checks.

 - The [case-study guide](docs/case-studies.md) explains how to run the tracked
models and formula lists. The [verification record](docs/case-study-resolution.md)
lists the results on several model-checking problems.

## Citation

To cite Evrostos, use the HSCC 2019 paper.

```latex
@inproceedings{AT2019Evrostos,
 author = {Anevlavis, Tzanis and Neider, Daniel and Phillipe, Matthew and Tabuada, Paulo},
 title = {Evrostos: The rLTL Verifier},
 booktitle = {Proceedings of the 22Nd ACM International Conference on Hybrid Systems: Computation and Control},
 series = {HSCC '19},
 year = {2019},
 isbn = {978-1-4503-6282-5},
 location = {Montreal, Quebec, Canada},
 pages = {218--223},
 numpages = {6},
 url = {http://doi.acm.org/10.1145/3302504.3311812},
 doi = {10.1145/3302504.3311812},
 acmid = {3311812},
 publisher = {ACM},
 address = {New York, NY, USA},
 keywords = {formal methods, model checking, robustness, temporal logic},
}
```

## More rLTL reading..

T. Anevlavis, M. Philippe, D. Neider, and P. Tabuada. 2018. Being Correct Is Not Enough: Efficient Verification Using Robust Linear Temporal Logic. ACM Transactions on Computational Logic (TOCL), Volume 23, Issue 2 Article No.: 8, Pages 1 - 39. https://doi.org/10.1145/3491216

T. Anevlavis, M. Philippe, D. Neider, and P. Tabuada. 2018. Verifying rLTL formulas: now faster than ever before!. 2018 IEEE Conference on Decision and Control. 1556–1561. https://doi.org/10.1109/CDC.2018.8619014

## Supported model checkers

A. Cimatti et al. *NuSMV 2: An OpenSource Tool for Symbolic Model Checking*.
Computer Aided Verification (CAV), 2002, pp. 359–364.

G. Holzmann. *The SPIN Model Checker: Primer and Reference Manual*.
Addison-Wesley Professional, 2003.
