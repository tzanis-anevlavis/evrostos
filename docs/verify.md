# Verify rLTL formulas on a model

Build with at least one native backend enabled. The command uses the pinned
checker from that build. CMake fetches the header-only nlohmann/json 3.12.0
release for the CLI and verifies its SHA-256 checksum. For an offline build,
set `FETCHCONTENT_SOURCE_DIR_NLOHMANN_JSON` to the extracted release directory.
The [NuSMV](nusmv.md#build) and [SPIN](spin.md#build) build instructions list the
checker dependencies.

```sh
cmake -S . -B build/verify -DEVROSTOS_ENABLE_NUSMV=ON -DEVROSTOS_ENABLE_SPIN=ON \
  -DFLEX_EXECUTABLE="$(brew --prefix flex)/bin/flex"
cmake --build build/verify --target evrostos_cli --parallel
build/verify/bin/evrostos verify --backend nusmv --model model.smv --formula 'rG p'
build/verify/bin/evrostos verify --backend spin --model model.pml --formula 'rG p' --output spin.json
build/verify/bin/evrostos verify --backend nusmv --model model.smv --formula-list formulas.txt
```

Use `--formula` for one rLTL expression or `--formula-list` to check several
independently on the same model. Relative paths resolve from
the current directory. `--timeout-s N` gives each attempted LTL bit check its
own deadline, including replay. It accepts positive whole seconds that fit the monotonic clock deadline and
defaults to 300 seconds (5 minutes) per bit. Backend-only builds can set
`EVROSTOS_BUILD_CLI=OFF`.

## Check one translated bit

`--bit b1|b2|b3|b4` selects one of the four LTL translations of each input
formula. The checker verifies that property on the model. For example,
`b3` of `rG p` asks whether every admitted execution visits `p` infinitely often.

```sh
evrostos verify --backend spin --model model.pml --formula 'rG p' --bit b3
```

The console prints `b3: holds`, `b3: violated`, or `b3: inconclusive`.
The JSON report identifies the `selected_bit` and records the native
`ltl_formula` when serialization succeeds. Each translated formula has one
entry in `checks`, with the usual diagnostics or replayed counterexample.
The result describes the selected bit. Omit `--bit` to determine the
five-valued result.

A decided bit exits with 0, an unresolved bit with 1, and an input or report
error with 2. A formula list applies the same bit to every entry. Its top-level
status is `completed` when all bits are decided, `inconclusive` when any is
unresolved, or `error` when an input or report error occurs.

## Native checker arguments

`--backend-args STAGE ARG...` configures one stage of the selected backend.
The group ends at the next Evrostos option or the end of the command. Supply
each native argument as a separate shell argument. Groups can appear before or
after `--backend` and apply to every attempted bit of every formula in the run.

| Backend | Stage | Supported arguments | Default |
| --- | --- | --- | --- |
| SPIN | `compile` | `-DMEMLIM=N` limits the generated verifier's allocator to N MiB (positive signed integer). | `-DMEMLIM=256` |
| SPIN | `compile` | `-O0` or `-O2` selects the C compiler optimization level for the generated verifier. | `-O0` |
| SPIN | `compile` | `-DCOLLAPSE` compresses repeated state-vector components. `-DMA=N` uses a minimized automaton with a fixed encoding width (2–1023 bytes). `-DMA` and `-DMA=1` select 100 bytes. | Full-state hash table |
| SPIN | `search` | `-mN` sets maximum search depth (signed integer of at least two). `-wN` sets the initial hash table size to 2^N buckets (2–59 on 64-bit builds, 2–27 on 32-bit builds). | `-m100000 -w18` |
| SPIN | `replay` | `-v` requests verbose output from the generated verifier. | Compact replay |
| NuSMV | `check` | `-df` skips reachable-state precomputation. Full-model LTL checks and counterexample replay still run. | NuSMV default |
| NuSMV | `check` | `-thresh N` sets the BDD conjunctive partition threshold (positive signed 32-bit integer). | `-thresh 1000` |

```sh
evrostos verify --backend spin --model train.pml --formula 'rG p => rF q' \
  --backend-args search -m250000 -w20 --backend-args replay -v

evrostos verify --backend nusmv --model model.smv --formula-list formulas.txt \
  --backend-args check -thresh 2000 --timeout-s 300 --output report.json
```

A supplied value replaces its default. Repeating the same setting emits it once.
Conflicting values, unsupported arguments, and invalid stages are invocation
errors (exit 2) before verification starts. The adapter selects each translated
property and controls the search mode and replay protocol. Both SPIN replay formats validate the witness.

`--max-output-mib N` sets the combined stdout and stderr limit for each checker
command in positive whole MiB (default 4). For SPIN this also bounds the trail read before
replay. Increase it when a valid counterexample exceeds the default. The JSON
report records the effective byte limit in `backend_configuration.max_output_bytes`.

## Formula lists

A `.txt` list contains one formula per line. Blank lines are ignored.
For example, the following list checks three properties:

```text
rG p
rF p
!p
```

The equivalent `.json` input is `["rG p", "rF p", "!p"]`. A list must
contain at least one entry. The CLI validates the file structure before
running the checker. It then checks each entry in order, including duplicates.
A syntax error in one formula produces a diagnostic for that entry, and
verification continues with the next one.

## Console and exit status

For five-valued verification, the CLI reports the following outcomes.

| Exit | Result | Example first line |
| --- | --- | --- |
| 0 | Exact robust value | `Exact value: 0011` |
| 1 | Several robust values remain possible | `Inconclusive: {0000, 0001}` |
| 2 | Input, invocation, or report error | `Error: model is not a regular file: model.smv` |

Every exact value, including `0000`, exits with 0. For an inconclusive run,
the console identifies each unresolved check and its reason. When a witness
exists, the console names its bit and the plain-text trace file. The final line gives the saved report path.
Invalid command syntax and report write failures go to standard error.

For a batch, exit 2 takes precedence if any entry has status `error`.
Otherwise the CLI exits with 1 if any entry is inconclusive, or 0 if all
values are exact.

## JSON report

The default output is `report.json` in the current directory. `--output FILE`
selects another path in an existing directory. A completed write atomically
replaces an existing regular report file. The report includes the backend
and absolute model path. A single-formula report includes the original formula.
A batch report includes the absolute `formula_list` path and an ordered
`results` array. Each entry contains its one-based `index`, original `formula`,
and the same result fields as a single-formula report. A malformed list produces
a top-level diagnostic and an empty `results` array.

Five-valued verification uses these result fields.

| `status` | Result fields |
| --- | --- |
| `exact` | `value` is one of `"0000"`, `"0001"`, `"0011"`, `"0111"`, or `"1111"`. |
| `inconclusive` | `possible_values` lists each remaining value in ascending algebraic order. |
| `error` | `diagnostic.message` explains the problem. Formula diagnostics include the byte offset (zero-based), line and byte column (one-based). |

The top-level `backend_configuration` records the pinned checker version,
the requested stage groups in input order, and the effective native argument
lists for the configurable stages. Effective lists include adapter defaults and
property or script selection. They describe the configured commands even when
a bit check skips a stage. An unavailable backend has `effective: null`. A batch
stores this configuration once.

For five-valued verification, `checks` lists attempted bits in execution order,
starting with `b4`. Each entry records the bit, backend stage, outcome
(`holds`, `violated`, `inconclusive`, or `execution_error`), and message.
An incomplete or failed check with a command record includes the last command's
stage, exit code, signal, timeout and truncation flags, bounded output streams,
and diagnostic. A later proof can establish an exact value even after a failed
check. The report retains both checks.

A validated violation adds `counterexample.bit` and `counterexample.trace`.
For exact values `0000`, `0001`, `0011`, and `0111`, the witness belongs to
`b4`, `b3`, `b2`, and `b1`, respectively. For example, if `b4` times out and
`b3` is violated, the report contains `["0000", "0001"]`, the `b4` diagnostic,
and the `b3` witness. NuSMV contributes its BDD-validated trace, and SPIN
contributes its readable trail replay. The report embeds this text before the
CLI releases its temporary checker files.

## Plain-text counterexamples

A run with a validated violation writes `counterexamples.txt` beside
`report.json`, including when the result is inconclusive. The file identifies
the rLTL formula and violated bit, followed by the checker's trace with its
original line breaks. Batch traces appear in input order, labeled with the
same formula numbers as the JSON results. On a case-insensitive filesystem,
`REPORT.JSON` and `report.json` both use `counterexamples.txt`. For a custom
report such as `spin.json`, the companion is `spin.json.counterexamples.txt`.
Rerunning the same report replaces its trace
or removes the previous generated trace when the run has no validated violation.

The JSON report uses UTF-8. Invalid byte sequences in filenames and checker output
are displayed as the Unicode replacement character.
