# Case-study results on macOS

The CLI established **179 of 200 values on the original models**. All 176 exact results with archived
reports matched. The three instructional results matched their regression
expectations.

| Original models | Exact / total |
| --- | ---: |
| HSCC19, WBS and instructional examples | 40 / 40 |
| RERS 2016, problems 101–105 | 100 / 100 |
| RERS 2017, problem 101 | 20 / 20 |
| RERS 2017, problem 102 | 15 / 20 |
| RERS 2019, problem 101 | 4 / 20 |

With default model-checker options, NuSMV 2.7.1 and SPIN 6.5.2 verified 114 formulas. Higher SPIN
limits accounted for 9 more, NuSMV with `-df` for 21 more, and bit-specific SPIN checks for 35 more.

## SPIN checks on the original models

Five formulas remain inconclusive on [RERS 2017/102](#rers17-102) and sixteen on
[RERS 2019/101](#rers19-101). The 2017 searches reached time or memory limits.
On each open 2019 formula, SPIN reached both depth and time limits across attempts.

The archived manifests used
bitstate hashing and depth limits of ten million (2017/102) and one hundred
million (2019/101). The academic wrapper read zero reported errors as a true
bit. The archived verdicts omit the depth reached and search coverage.
The CLI requires a completed exhaustive search to establish a true bit.

This command reproduces the `b3` proof for RERS 2017/102 formula 2. Together
with the replayed counterexample for `b2`, it establishes `0011`.

```sh
build/verify/bin/evrostos verify --backend spin \
  --model case_studies/RERS/rers17/problem102.pml \
  --formula 'pc4t3 rR (!pc3t6c2t2 | pc4t3 | (!pc4t2 rU pc4t5c3t3))' --bit b3 \
  --backend-args compile -O2 -DMA=256 -DMEMLIM=4096 \
  --backend-args search -m10000000 -w22 --timeout-s 43200 --max-output-mib 128 \
  --output build/verify/rers17-102-02-b3.json
```

## Model checker settings

Compact replay retained the counterexamples for RERS 2016/103 formula 8
(`0011`) and 2016/104 formula 1 (`0001`).
Their verbose traces exceeded the default 4 MiB output limit.

At the default 300 seconds per bit and 256 MiB of verifier memory, raising
SPIN's search depth from 100,000 to 250,000 established `0011` for eight
formulas. These were 2, 7, and 12 on RERS 2016/104 and 5, 6, 10, 11, and
12 on RERS 2017/101.

For RERS 2016/104 formula 16, the default 4 MiB output limit truncated
the counterexample replay. With
`--backend-args compile -DMEMLIM=1536 --backend-args search -m750000 -w21
--max-output-mib 128 --timeout-s 1200`, the CLI retained the complete 8 MiB
trace and returned `0011`.

For selected-bit searches, the expected value identified the queries. Only
completed checks on the same model and formula contributed to its result.
SPIN used `-O2` with collapse compression or `-DMA=256` and proof search
depths of three or ten million transitions. For example, RERS 2016/105
formula 20 returned `0111` after 22 minutes for the proof and 11 for replay.

SPIN’s lossless storage modes trade search speed for memory. On RERS
2017/102 formula 2, doubling the memory available with collapse compression
let SPIN store 44 million states instead of 25 million. Both searches still
exhausted memory.

<details>
<summary>Compare SPIN storage modes and memory limits on the original RERS models</summary>

The public CLI checked three original models with `-m1000000 -w20`, a
1,536 MiB verifier allocation limit, and a 48 MiB output limit. Each measurement below concerns the search for `b3`.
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
memory at 21,614,682 states. All three collapse runs retained a replayed counterexample.

For 2017/102 formula 2, two runs with `-O2 -DCOLLAPSE` and a deadline of
1,800 seconds measured the effect of increasing memory on the `b3` proof.

| Memory limit | States stored | Maximum depth | Time to memory limit |
| --- | ---: | ---: | ---: |
| 1,536 MiB | 24,697,940 | 220,038 | 496 s |
| 3,072 MiB | 44,164,435 | 220,038 | 948 s |

</details>

## NuSMV boundary checks

The HSCC19 manifests request cone-of-influence reduction, omit reachable-state
precomputation, enable dynamic BDD reordering, and suppress counterexamples.
A separate native NuSMV check used the C++ translations for original AAC
and telephone. The expected values selected the queries.

All 21 positive boundaries held with `-s -df -coi` and `set dynamic_reorder`.
The 11 adjacent negative boundaries failed on the full model with `-s -df`.
NuSMV replayed every counterexample using `execute_traces -e bdd -a`.
Evaluation of the original rLTL formula on each replayed prefix and cycle
returned its expected value. On original AAC, each selected cycle also
satisfied all five fairness conditions in Environment, TSAFE, and Controller.
The other ten formulas have value `1111`.

<details>
<summary>Reproduce the native NuSMV checks for telephone formula 1</summary>

Run from the repository root with the NuSMV-enabled build in `build/verify`.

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

</details>

## Results by model

Formula numbers follow each model’s manifest. All exact values matched their
references. Original AAC and telephone timed out on every formula with the
default NuSMV arguments and 300 seconds per bit. Their tables show the exact
results obtained with `--backend-args check -df --timeout-s 1800`.

Each RERS result combines completed SPIN checks on the same original model and
formula. For an inconclusive formula, braces enclose the remaining possible
values. The last column identifies the bit whose proof would establish the
archived value.

### aac-original

[aac_original.smv](../case_studies/HSCC19/aac_original.smv), [formula list](../case_studies/HSCC19/input_AAC_rLTL.txt), [archived report](../case_studies/HSCC19/expected_results/aac_original_rLTL.txt).

| Formula | Result |
| ---: | --- |
| 1 | `1111` |
| 2 | `1111` |
| 3 | `1111` |
| 4 | `1111` |
| 5 | `1111` |
| 6 | `1111` |
| 7 | `1111` |
| 8 | `1111` |
| 9 | `0001` |
| 10 | `0001` |
| 11 | `0011` |
| 12 | `1111` |

### aac-abstract

[aac_abstract.smv](../case_studies/HSCC19/aac_abstract.smv), [formula list](../case_studies/HSCC19/input_AAC_rLTL.txt), [archived report](../case_studies/HSCC19/expected_results/aac_abstract_rLTL.txt).

| Formula | Result | Seconds per bit |
| ---: | --- | ---: |
| 1 | `1111` | 300 |
| 2 | `1111` | 300 |
| 3 | `0011` | 300 |
| 4 | `0011` | 300 |
| 5 | `0000` | 300 |
| 6 | `0001` | 300 |
| 7 | `0001` | 300 |
| 8 | `1111` | 300 |
| 9 | `0001` | 300 |
| 10 | `0001` | 300 |
| 11 | `0001` | 300 |
| 12 | `1111` | 300 |

### telephone

[telephone.smv](../case_studies/HSCC19/telephone.smv), [formula list](../case_studies/HSCC19/input_telephone_rLTL.txt), [archived report](../case_studies/HSCC19/expected_results/telephone_rLTL.txt).

| Formula | Result |
| ---: | --- |
| 1 | `0001` |
| 2 | `0011` |
| 3 | `0001` |
| 4 | `0001` |
| 5 | `0011` |
| 6 | `0011` |
| 7 | `1111` |
| 8 | `0001` |
| 9 | `0001` |

### motivating-example

[mot_example.smv](../case_studies/HSCC19/mot_example.smv), [formula list](../case_studies/HSCC19/input_mot_example.txt), [archived report](../case_studies/HSCC19/expected_results/mot_exampleReport.txt).

| Formula | Result | Seconds per bit |
| ---: | --- | ---: |
| 1 | `0001` | 300 |

### wbs

[wbs_arch4_flattened_misreads_pedal_L.smv](../case_studies/WBS/wbs_arch4_flattened_misreads_pedal_L.smv), [formula list](../case_studies/WBS/input-wbs_arch4_flattened_misreads_pedal_L.txt), [archived report](../case_studies/WBS/evrostos-report-wbs_arch4_flattened_misreads_pedal_L.txt).

| Formula | Result | Seconds per bit |
| ---: | --- | ---: |
| 1 | `0111` | 300 |
| 2 | `0011` | 300 |
| 3 | `0011` | 300 |

### train

[train.pml](../case_studies/instructional_example/train.pml), [formula list](../case_studies/instructional_example/inputfileSPIN.txt).

| Formula | Result | Seconds per bit |
| ---: | --- | ---: |
| 1 | `1111` | 300 |
| 2 | `0000` | 300 |

### pci

[pci.smv](../case_studies/instructional_example/pci.smv), [formula list](../case_studies/instructional_example/inputfileNuSMV.txt).

| Formula | Result | Seconds per bit |
| ---: | --- | ---: |
| 1 | `0011` | 300 |

### rers16-101

[problem101.pml](../case_studies/RERS/rers16/problem101.pml), [formula list](../case_studies/RERS/rers16/problem101.txt), [archived report](../case_studies/RERS/rers16/evrostos-report-problem101.txt).

| Formula | Result |
| ---: | --- |
| 1 | `1111` |
| 2 | `0111` |
| 3 | `1111` |
| 4 | `0000` |
| 5 | `1111` |
| 6 | `1111` |
| 7 | `1111` |
| 8 | `0011` |
| 9 | `1111` |
| 10 | `1111` |
| 11 | `1111` |
| 12 | `1111` |
| 13 | `0111` |
| 14 | `0011` |
| 15 | `1111` |
| 16 | `1111` |
| 17 | `0011` |
| 18 | `0111` |
| 19 | `1111` |
| 20 | `0111` |

### rers16-102

[problem102.pml](../case_studies/RERS/rers16/problem102.pml), [formula list](../case_studies/RERS/rers16/problem102.txt), [archived report](../case_studies/RERS/rers16/evrostos-report-problem102.txt).

| Formula | Result |
| ---: | --- |
| 1 | `1111` |
| 2 | `0011` |
| 3 | `1111` |
| 4 | `0011` |
| 5 | `1111` |
| 6 | `1111` |
| 7 | `1111` |
| 8 | `0011` |
| 9 | `1111` |
| 10 | `1111` |
| 11 | `1111` |
| 12 | `1111` |
| 13 | `0111` |
| 14 | `0011` |
| 15 | `1111` |
| 16 | `1111` |
| 17 | `1111` |
| 18 | `1111` |
| 19 | `0011` |
| 20 | `1111` |

### rers16-103

[problem103.pml](../case_studies/RERS/rers16/problem103.pml), [formula list](../case_studies/RERS/rers16/problem103.txt), [archived report](../case_studies/RERS/rers16/evrostos-report-problem103.txt).

| Formula | Result |
| ---: | --- |
| 1 | `1111` |
| 2 | `0011` |
| 3 | `1111` |
| 4 | `0111` |
| 5 | `0111` |
| 6 | `0011` |
| 7 | `0011` |
| 8 | `0011` |
| 9 | `0011` |
| 10 | `1111` |
| 11 | `0011` |
| 12 | `1111` |
| 13 | `1111` |
| 14 | `0011` |
| 15 | `0111` |
| 16 | `0011` |
| 17 | `1111` |
| 18 | `1111` |
| 19 | `1111` |
| 20 | `0111` |

### rers16-104

[problem104.pml](../case_studies/RERS/rers16/problem104.pml), [formula list](../case_studies/RERS/rers16/problem104.txt), [archived report](../case_studies/RERS/rers16/evrostos-report-problem104.txt).

| Formula | Result |
| ---: | --- |
| 1 | `0001` |
| 2 | `0011` |
| 3 | `1111` |
| 4 | `1111` |
| 5 | `1111` |
| 6 | `0111` |
| 7 | `0011` |
| 8 | `1111` |
| 9 | `1111` |
| 10 | `1111` |
| 11 | `1111` |
| 12 | `0011` |
| 13 | `0111` |
| 14 | `0111` |
| 15 | `0001` |
| 16 | `0011` |
| 17 | `1111` |
| 18 | `1111` |
| 19 | `1111` |
| 20 | `1111` |

### rers16-105

[problem105.pml](../case_studies/RERS/rers16/problem105.pml), [formula list](../case_studies/RERS/rers16/problem105.txt), [archived report](../case_studies/RERS/rers16/evrostos-report-problem105.txt).

| Formula | Result |
| ---: | --- |
| 1 | `1111` |
| 2 | `0011` |
| 3 | `1111` |
| 4 | `1111` |
| 5 | `0111` |
| 6 | `1111` |
| 7 | `0011` |
| 8 | `1111` |
| 9 | `1111` |
| 10 | `0111` |
| 11 | `0111` |
| 12 | `0011` |
| 13 | `0011` |
| 14 | `1111` |
| 15 | `1111` |
| 16 | `0111` |
| 17 | `0011` |
| 18 | `1111` |
| 19 | `0011` |
| 20 | `0111` |

### rers17-101

[problem101.pml](../case_studies/RERS/rers17/problem101.pml), [formula list](../case_studies/RERS/rers17/problem101.txt), [archived report](../case_studies/RERS/rers17/evrostos-report-problem101.txt).

| Formula | Result |
| ---: | --- |
| 1 | `0111` |
| 2 | `1111` |
| 3 | `0001` |
| 4 | `1111` |
| 5 | `0011` |
| 6 | `0011` |
| 7 | `1111` |
| 8 | `0001` |
| 9 | `0001` |
| 10 | `0011` |
| 11 | `0011` |
| 12 | `0011` |
| 13 | `1111` |
| 14 | `0111` |
| 15 | `0001` |
| 16 | `1111` |
| 17 | `0011` |
| 18 | `1111` |
| 19 | `0011` |
| 20 | `1111` |

### rers17-102

[problem102.pml](../case_studies/RERS/rers17/problem102.pml), [formula list](../case_studies/RERS/rers17/problem102.txt), [archived report](../case_studies/RERS/rers17/evrostos-report-problem102.txt).

| Formula | Result | Proof needed to match archive |
| ---: | --- | --- |
| 1 | `1111` | — |
| 2 | `0011` | — |
| 3 | `1111` | — |
| 4 | `0001` | — |
| 5 | `{0001, 0011, 0111}` | `b2` |
| 6 | `1111` | — |
| 7 | `{0001, 0011, 0111}` | `b2` |
| 8 | `{0001, 0011, 0111}` | `b2` |
| 9 | `1111` | — |
| 10 | `{0001, 0011}` | `b3` |
| 11 | `0011` | — |
| 12 | `0011` | — |
| 13 | `1111` | — |
| 14 | `1111` | — |
| 15 | `1111` | — |
| 16 | `1111` | — |
| 17 | `1111` | — |
| 18 | `0011` | — |
| 19 | `1111` | — |
| 20 | `{0001, 0011, 0111, 1111}` | `b1` |

### rers19-101

[problem101.pml](../case_studies/RERS/rers19/problem101.pml), [formula list](../case_studies/RERS/rers19/problem101.txt), [archived report](../case_studies/RERS/rers19/evrostos-report-problem101.txt).

| Formula | Result | Proof needed to match archive |
| ---: | --- | --- |
| 1 | `{0001, 0011, 0111, 1111}` | `b1` |
| 2 | `{0001, 0011, 0111, 1111}` | `b1` |
| 3 | `1111` | — |
| 4 | `{0001, 0011}` | `b3` |
| 5 | `0000` | — |
| 6 | `{0001, 0011, 0111, 1111}` | `b1` |
| 7 | `{0001, 0011, 0111, 1111}` | `b1` |
| 8 | `{0001, 0011, 0111, 1111}` | `b1` |
| 9 | `{0001, 0011}` | `b3` |
| 10 | `{0001, 0011, 0111, 1111}` | `b1` |
| 11 | `{0001, 0011, 0111, 1111}` | `b1` |
| 12 | `{0001, 0011, 0111, 1111}` | `b1` |
| 13 | `{0001, 0011, 0111, 1111}` | `b1` |
| 14 | `{0001, 0011}` | `b3` |
| 15 | `{0001, 0011, 0111, 1111}` | `b1` |
| 16 | `{0001, 0011, 0111, 1111}` | `b1` |
| 17 | `{0001, 0011, 0111, 1111}` | `b1` |
| 18 | `0000` | — |
| 19 | `0000` | — |
| 20 | `{0001, 0011, 0111, 1111}` | `b1` |
