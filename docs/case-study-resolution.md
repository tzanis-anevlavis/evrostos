# Case-study results on macOS

By November 29, 2026, the CLI had established **176 of 200 values on the
original models**. All 173 exact results with archived
reports matched. The three instructional results matched their regression
expectations. All 24 open formulas are in RERS.

| Original models | Exact / total |
| --- | ---: |
| HSCC19, WBS and instructional examples | 40 / 40 |
| RERS 2016, problems 101–105 | 100 / 100 |
| RERS 2017, problem 101 | 20 / 20 |
| RERS 2017, problem 102 | 12 / 20 |
| RERS 2019, problem 101 | 4 / 20 |

The default checker runs established 114 values. Increased SPIN limits
established nine more, NuSMV `-df` established 21, and selected-bit SPIN
checks established the remaining 32. For intermediate values, the direct
checks include both an exhaustive proof and the adjacent replayed violation.
The [rendezvous experiment](#rers-rendezvous-checks) used separate models.
Its results are excluded from these counts.

## Open checks on the original models

Formula numbers follow the original manifests. Each row groups formulas
by the bounds established so far and the bit that would establish the archived value.

| Model | Formula numbers | Established boundaries | Possible values | Proof needed to match archive |
| --- | --- | --- | --- | --- |
| 2017/102 | 2, 10, 11, 12 | `b4` holds, `b2` violated | `{0001, 0011}` | `b3` |
| 2017/102 | 5, 7, 8 | `b4` holds, `b1` violated | `{0001, 0011, 0111}` | `b2` |
| 2017/102 | 20 | `b4` holds | `{0001, 0011, 0111, 1111}` | `b1` |
| 2019/101 | 4, 9, 14 | `b4` holds, `b2` violated | `{0001, 0011}` | `b3` |
| 2019/101 | 1, 2, 6–8, 10–13, 15–17, 20 | `b4` holds | `{0001, 0011, 0111, 1111}` | `b1` |

The 2017 searches encountered deadlines or memory limits, and some also
reached their depth bound. The 2019 searches reached the depth bound and
deadline on each open formula across attempts. The archived manifests used
bitstate hashing and depth limits of ten million (2017/102) and one hundred
million (2019/101). The academic wrapper read zero reported errors as a true
bit. The archived verdicts omit the depth reached and search coverage.
The CLI requires a completed exhaustive search to establish a true bit.

For example, this checks the missing `b3` boundary of 2017/102 formula 2
on the original Promela model with a twelve-hour deadline.

```sh
build/verify/bin/evrostos verify --backend spin \
  --model case_studies/RERS/rers17/problem102.pml \
  --formula 'pc4t3 rR (!pc3t6c2t2 | pc4t3 | (!pc4t2 rU pc4t5c3t3))' --bit b3 \
  --backend-args compile -O2 -DMA=256 -DMEMLIM=4096 \
  --backend-args search -m10000000 -w22 --timeout-s 43200 --max-output-mib 128 \
  --output build/verify/rers17-102-02-b3.json
```

## Checker settings for the original models

The CLI ran the 12 original AAC formulas and nine telephone formulas as two
batches with `--backend-args check -df --timeout-s 1800`. Each batch took one
model snapshot and reused its totality and fair-execution checks. All selected
properties ran on the full model. Every result below `1111` included a
BDD-replayed counterexample for the violated boundary.

Compact replay retained the counterexamples for RERS 2016/103 formula 8
(`0011`, violated `b2`) and 2016/104 formula 1 (`0001`, violated `b3`).
Their verbose traces exceeded the default 4 MiB output limit.

At the default 300 seconds per bit and 256 MiB of verifier memory, raising
SPIN's search depth from 100,000 to 250,000 established `0011` for eight
formulas. These were 2, 7, and 12 on RERS 2016/104 and 5, 6, 10, 11, and
12 on RERS 2017/101. In each case SPIN proved `b3` and replayed a `b2` violation.

For RERS 2016/104 formula 16, direct SPIN search proved `b3` and found a
`b2` violation. The default 4 MiB output limit truncated its replay. With
`--backend-args compile -DMEMLIM=1536 --backend-args search -m750000 -w21
--max-output-mib 128 --timeout-s 1200`, the CLI retained the complete 8 MiB
trace and returned `0011`.

### SPIN storage and search limits

The public CLI checked three original models with `-m1000000 -w20`, a
1,536 MiB verifier allocation limit, and a 48 MiB output limit. Each formula has reference value `0011`. The limiting proof is `b3`.
All runs kept `-DNOREDUCE` and enabled acceptance-cycle checking.

At 120 seconds per bit, the last `b3` progress line gave the following stored
state counts (millions) and verifier memory (MiB). SPIN reports progress at
intervals, so these figures are lower bounds on work done before the deadline.

| Compile settings | 2016/105 #7 | 2017/102 #2 | 2019/101 #4 |
| --- | ---: | ---: | ---: |
| `-O0` | 4 / 428 | 3 / 336 | 5 / 626 |
| `-O2` | 7 / 680 | 6 / 642 | 9 / 1,053 |
| `-O2 -DCOLLAPSE` | 7 / 467 | 6 / 413 | 9 / 642 |
| `-O2 -DMA=256` | 4 / 49 | 3 / 49 | 4 / 49 |

At 360 seconds, automaton storage reached 13, 11, and 15 million stored
states on `b3`, respectively. All three searches timed out. With
`-O2 -DCOLLAPSE`, the first two searches reached 22 million and 18 million
states. The third hit the one-million-transition depth bound and exhausted
memory at 21,614,682 states. All three collapse runs retained the `b2` witness.

For 2017/102 formula 2, two runs with `-O2 -DCOLLAPSE` and a deadline of
1,800 seconds measured the effect of increasing memory on the `b3` proof.

| Memory limit | States stored | Maximum depth | Time to memory limit |
| --- | ---: | ---: | ---: |
| 1,536 MiB | 24,697,940 | 220,038 | 496 s |
| 3,072 MiB | 44,164,435 | 220,038 | 948 s |

Both runs proved `b4` and replayed a violation of `b2`, leaving `{0001, 0011}`.

### Selected LTL boundaries on the original models

Selected-bit runs established 32 additional values. The archived value
identified which bits to check. SPIN evaluated those bits on the original
Promela processes. A proof of `b1` suffices for `1111`. An intermediate value
requires a proof of its strongest true bit and a replayed violation of the
adjacent stronger bit. Outcomes from separate runs were combined only for
the same model and formula.

For example, on 2016/105 formula 20, SPIN proved `b2` in 22 minutes and
replayed a `b1` violation in 11 minutes, establishing `0111`. The selected
searches used `-O2` with collapse compression or `-DMA=256` automaton storage.
Proof attempts used depth limits of three or ten million transitions.
The [open checks](#open-checks-on-the-original-models) list the boundaries
still missing on each original model.

## Reference values by formula

Each cell lists the one-based formula numbers with that value. The
[default-checker results](case-study-results.md) link to the model, formula list,
and reference for each row.

| Model | `0000` | `0001` | `0011` | `0111` | `1111` |
| --- | --- | --- | --- | --- | --- |
| aac-original | — | 9–10 | 11 | — | 1–8, 12 |
| aac-abstract | 5 | 6–7, 9–11 | 3–4 | — | 1–2, 8, 12 |
| telephone | — | 1, 3–4, 8–9 | 2, 5–6 | — | 7 |
| motivating-example | — | 1 | — | — | — |
| wbs | — | — | 2–3 | 1 | — |
| train | 2 | — | — | — | 1 |
| pci | — | — | 1 | — | — |
| rers16-101 | 4 | — | 8, 14, 17 | 2, 13, 18, 20 | 1, 3, 5–7, 9–12, 15–16, 19 |
| rers16-102 | — | — | 2, 4, 8, 14, 19 | 13 | 1, 3, 5–7, 9–12, 15–18, 20 |
| rers16-103 | — | — | 2, 6–9, 11, 14, 16 | 4–5, 15, 20 | 1, 3, 10, 12–13, 17–19 |
| rers16-104 | — | 1, 15 | 2, 7, 12, 16 | 6, 13–14 | 3–5, 8–11, 17–20 |
| rers16-105 | — | — | 2, 7, 12–13, 17, 19 | 5, 10–11, 16, 20 | 1, 3–4, 6, 8–9, 14–15, 18 |
| rers17-101 | — | 3, 8–9, 15 | 5–6, 10–12, 17, 19 | 1, 14 | 2, 4, 7, 13, 16, 18, 20 |
| rers17-102 | — | 4 | 2, 10–12, 18 | 5, 7–8 | 1, 3, 6, 9, 13–17, 19–20 |
| rers19-101 | 5, 18–19 | — | 4, 9, 14 | — | 1–3, 6–8, 10–13, 15–17, 20 |

## NuSMV boundary checks

The HSCC19 manifests request cone-of-influence reduction, omit reachable-state
precomputation, enable dynamic BDD reordering, and suppress counterexamples.
For original AAC and telephone, the C++ translator supplied the LTL formulas.
The archived value selected which boundaries to test. NuSMV 2.7.1 had to
establish each boundary independently. For example, `0001` requires a proof
of `b4` and a counterexample for `b3`.

All 21 positive boundaries held with `-s -df -coi` and `set dynamic_reorder`.
The 11 adjacent negative boundaries failed on the full model with `-s -df`.
NuSMV replayed every counterexample using `execute_traces -e bdd -a`.
Evaluation of the original rLTL formula on each replayed prefix and cycle
returned its expected value. On original AAC, each selected cycle also
satisfied all five fairness conditions in Environment, TSAFE, and Controller.
The other ten formulas have value `1111`; a proof of `b1` suffices.

For telephone formula 1, the translation driver prints bits in order from
`b1` to `b4`. Run from the repository root with a test-enabled build.

```sh
printf '%s\n' 'rG( !(tt1 & d12) | td2 )' |
  build/verify/tests/translation_test_driver serialize-nusmv
```

The following NuSMV sessions reproduce the proof and the full-model replay.

```sh
build/verify/nusmv-build/NuSMV -s -df -coi -int <<'END'
set dynamic_reorder
read_model -i case_studies/HSCC19/telephone.smv
go
check_ltlspec -p "(F ((! (tt1 & d12)) | td2))"
quit
END

build/verify/nusmv-build/NuSMV -s -df -int <<'END'
set dynamic_reorder
read_model -i case_studies/HSCC19/telephone.smv
go
check_ltlspec -p "(G (F ((! (tt1 & d12)) | td2)))"
execute_traces -e bdd -a
quit
END
```

## RERS rendezvous checks

The 57 formulas cover 2016/104 number 16, all of 2016/105, all except number 4
of 2017/102, and all except numbers 5, 18, and 19 of 2019/101. Three of these
models used bitstate hashing in the archived runs. SPIN 6.5.2 used exhaustive
state storage for the proofs below.

The reduced models encode the zero-capacity channels, local transitions,
listener, and proposition definitions of the original Promela models. A generated transition pairs a sender and a
receiver on the same channel and message, requires both local guards, and
updates their private states. The environment can offer any of its listed
messages. Receiving a visible message updates the last observed action.
A `nop` exchange preserves it. Messages that satisfy none of the selected
formula's propositions share one observation.

This reduction preserves the sequence of proposition valuations up to
repetition. In the original model, a state's single outer guard only prepares
the component to communicate. After a visible rendezvous the receiver's atomic
sequence publishes to the listener, which records the action before another
component can publish. Completing private assignments and preparing other
participants can repeat the current observation. These local steps cannot run
forever without another exchange. Conversely, each enabled pair in the reduced
model can execute by scheduling the corresponding original participants.
At a deadlock, an explicit self-loop repeats the final observation. All 57
formulas and their translated bits omit the next operator, so these repetitions
preserve their values.

SPIN returned 34 results of `1111`, 15 of `0011`, and eight of `0111`.
For each of the 23 results below `1111`, a separate replay on the original
Promela model confirmed the violated boundary. Where the original search had
not supplied a suitable cyclic trail, a never claim matched a candidate
sequence of observed actions. SPIN searched the original processes for that
sequence and replayed the trail. Evaluating the publications in the original
replay with both the direct rLTL semantics and the translated LTL bits
confirmed the value for each of the 23 witnesses.

For RERS 2019/101 formula 9, SPIN proved `b3` on the reduced model and
replayed a `b2` violation on the original model. The `b3` proof on the
original model remains open.
