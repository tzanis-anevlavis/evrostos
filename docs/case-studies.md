# Case-study verification

The case-study suite runs the verification CLI on 200 model–formula pairs
across 15 models. Archived reports supply the expected values for
197 pairs. The three instructional examples use values established with the
pinned checkers. The [verification record](case-study-resolution.md) lists the results.

## Run on macOS

Build the [CLI with both pinned checkers](verify.md). Run the motivating
example and train model from the repository root:

```sh
python3 tests/case_studies.py build/verify/bin/evrostos \
  --case motivating-example --case train --output-dir build/case-studies
```

Use `--help` to list the case names, or omit `--case` to run all 15 models
with default checker arguments. Each run
writes its formula lists, JSON reports, and available traces under
`--output-dir`. To change the default deadline of 300 seconds per bit, pass
`--timeout-s N`. CTest runs train and RERS 2016/101 with SPIN, and the motivating example
and WBS with NuSMV.

## Comparing results

For abstract AAC the runner uses the AAC formula list with the abstract model.
For telephone it selects `telephone.smv`, which defines the propositions in
the archived list.

The runner matches each formula to its number and text in the archived report
before comparing values. For each exact result, the runner validates the
checker evidence that determines the value. When a counterexample exists, it
also checks that the numbered trace in `counterexamples.txt` matches the JSON report.

The runner exits successfully when every selected formula has its expected
exact value. For an inconclusive formula it reports the unresolved bits and
their checker diagnostics, even if the expected value lies in the remaining
set. The [per-formula results](case-study-resolution.md#results-by-model) include the manifests,
models and archived reports for each study.

## Using a manifest directly with the CLI

The runner reads the archived manifests directly. To run a formula from a
manifest yourself, use the following options.

| Archived I/O | C++ CLI |
| --- | --- |
| `Model checker:` and `Model name:` | Pass `--backend spin --model FILE.pml` or `--backend nusmv --model FILE.smv`. |
| Numbered `rLTLspecs:` section | Copy the formulas in order, one per line, to a text file and pass `--formula-list FILE.txt`. Omit the section header and count. Use `--formula '...'` for a single formula. |
| `flags:` | Select the supported [backend stage and arguments](verify.md#native-checker-arguments). The adapter controls property selection, search mode and replay. |
| Archived text report | `--output PATH` names the JSON report. A replayed witness also appears in the [plain-text companion](verify.md#plain-text-counterexamples). An inconclusive result includes the possible values and checker diagnostics. |
