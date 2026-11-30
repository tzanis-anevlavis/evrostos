# macOS case-study results with default checker arguments

The tables identify the values, checker limits, and bits with replayed counterexamples for the
15 original models using NuSMV 2.7.1 and SPIN 6.5.2. The deadline column gives
seconds per attempted LTL bit. Braces enclose the values compatible with the
completed checks. Formula numbers follow each model’s rLTL manifest.

On macOS arm64, the default checker arguments established 114 of 200 values
across the baseline runs. Of the 86 inconclusive pairs, 21 reached the NuSMV
deadline. Among the 65 SPIN pairs, 56 encountered the 256 MiB memory limit,
25 reached the 100,000-transition depth limit, and one reached its deadline.
A formula can encounter different limits on different bits. For later results
with other settings, see the [original-model verification record](case-study-resolution.md).

## aac-original

[aac_original.smv](../case_studies/HSCC19/aac_original.smv), [formula list](../case_studies/HSCC19/input_AAC_rLTL.txt), [academic report](../case_studies/HSCC19/expected_results/aac_original_rLTL.txt).

| Formula | Reference | Result | Seconds per bit | Evidence |
| ---: | --- | --- | ---: | --- |
| 1 | `1111` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 2 | `1111` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 3 | `1111` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 4 | `1111` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 5 | `1111` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 6 | `1111` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 7 | `1111` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 8 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 checking (deadline) |
| 9 | `0001` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 10 | `0001` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 11 | `0011` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 12 | `1111` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |

## aac-abstract

[aac_abstract.smv](../case_studies/HSCC19/aac_abstract.smv), [formula list](../case_studies/HSCC19/input_AAC_rLTL.txt), [academic report](../case_studies/HSCC19/expected_results/aac_abstract_rLTL.txt).

| Formula | Reference | Result | Seconds per bit | Evidence |
| ---: | --- | --- | ---: | --- |
| 1 | `1111` | `1111` | 300 | b1 holds |
| 2 | `1111` | `1111` | 300 | b1 holds |
| 3 | `0011` | `0011` | 300 | b2 witness |
| 4 | `0011` | `0011` | 300 | b2 witness |
| 5 | `0000` | `0000` | 300 | b4 witness |
| 6 | `0001` | `0001` | 300 | b3 witness |
| 7 | `0001` | `0001` | 300 | b3 witness |
| 8 | `1111` | `1111` | 300 | b1 holds |
| 9 | `0001` | `0001` | 300 | b3 witness |
| 10 | `0001` | `0001` | 300 | b3 witness |
| 11 | `0001` | `0001` | 300 | b3 witness |
| 12 | `1111` | `1111` | 300 | b1 holds |

## telephone

[telephone.smv](../case_studies/HSCC19/telephone.smv), [formula list](../case_studies/HSCC19/input_telephone_rLTL.txt), [academic report](../case_studies/HSCC19/expected_results/telephone_rLTL.txt).

| Formula | Reference | Result | Seconds per bit | Evidence |
| ---: | --- | --- | ---: | --- |
| 1 | `0001` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 2 | `0011` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 3 | `0001` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 4 | `0001` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 5 | `0011` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 6 | `0011` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 7 | `1111` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 8 | `0001` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |
| 9 | `0001` | `{0000, 0001, 0011, 0111, 1111}` | 300 | b4, b3, b2, b1 checking (deadline) |

## motivating-example

[mot_example.smv](../case_studies/HSCC19/mot_example.smv), [formula list](../case_studies/HSCC19/input_mot_example.txt), [academic report](../case_studies/HSCC19/expected_results/mot_exampleReport.txt).

| Formula | Reference | Result | Seconds per bit | Evidence |
| ---: | --- | --- | ---: | --- |
| 1 | `0001` | `0001` | 300 | b3 witness |

## wbs

[wbs_arch4_flattened_misreads_pedal_L.smv](../case_studies/WBS/wbs_arch4_flattened_misreads_pedal_L.smv), [formula list](../case_studies/WBS/input-wbs_arch4_flattened_misreads_pedal_L.txt), [academic report](../case_studies/WBS/evrostos-report-wbs_arch4_flattened_misreads_pedal_L.txt).

| Formula | Reference | Result | Seconds per bit | Evidence |
| ---: | --- | --- | ---: | --- |
| 1 | `0111` | `0111` | 300 | b1 witness |
| 2 | `0011` | `0011` | 300 | b2 witness |
| 3 | `0011` | `0011` | 300 | b2 witness |

## train

[train.pml](../case_studies/instructional_example/train.pml), [formula list](../case_studies/instructional_example/inputfileSPIN.txt).

| Formula | Reference | Result | Seconds per bit | Evidence |
| ---: | --- | --- | ---: | --- |
| 1 | `1111` | `1111` | 300 | b1 holds |
| 2 | `0000` | `0000` | 300 | b4 witness |

## pci

[pci.smv](../case_studies/instructional_example/pci.smv), [formula list](../case_studies/instructional_example/inputfileNuSMV.txt).

| Formula | Reference | Result | Seconds per bit | Evidence |
| ---: | --- | --- | ---: | --- |
| 1 | `0011` | `0011` | 300 | b2 witness |

## rers16-101

[problem101.pml](../case_studies/RERS/rers16/problem101.pml), [formula list](../case_studies/RERS/rers16/problem101.txt), [academic report](../case_studies/RERS/rers16/evrostos-report-problem101.txt).

| Formula | Reference | Result | Seconds per bit | Evidence |
| ---: | --- | --- | ---: | --- |
| 1 | `1111` | `1111` | 30 | b1 holds |
| 2 | `0111` | `0111` | 30 | b1 witness |
| 3 | `1111` | `1111` | 30 | b1 holds |
| 4 | `0000` | `0000` | 30 | b4 witness |
| 5 | `1111` | `1111` | 30 | b1 holds |
| 6 | `1111` | `1111` | 30 | b1 holds |
| 7 | `1111` | `1111` | 30 | b1 holds |
| 8 | `0011` | `0011` | 30 | b2 witness |
| 9 | `1111` | `1111` | 30 | b1 holds |
| 10 | `1111` | `1111` | 30 | b1 holds |
| 11 | `1111` | `1111` | 30 | b1 holds |
| 12 | `1111` | `1111` | 30 | b1 holds |
| 13 | `0111` | `0111` | 30 | b1 witness |
| 14 | `0011` | `0011` | 30 | b2 witness |
| 15 | `1111` | `1111` | 30 | b1 holds |
| 16 | `1111` | `1111` | 30 | b1 holds |
| 17 | `0011` | `0011` | 30 | b2 witness |
| 18 | `0111` | `0111` | 30 | b1 witness |
| 19 | `1111` | `1111` | 30 | b1 holds |
| 20 | `0111` | `0111` | 30 | b1 witness |

## rers16-102

[problem102.pml](../case_studies/RERS/rers16/problem102.pml), [formula list](../case_studies/RERS/rers16/problem102.txt), [academic report](../case_studies/RERS/rers16/evrostos-report-problem102.txt).

| Formula | Reference | Result | Seconds per bit | Evidence |
| ---: | --- | --- | ---: | --- |
| 1 | `1111` | `1111` | 30 | b1 holds |
| 2 | `0011` | `0011` | 30 | b2 witness |
| 3 | `1111` | `1111` | 30 | b1 holds |
| 4 | `0011` | `0011` | 30 | b2 witness |
| 5 | `1111` | `1111` | 30 | b1 holds |
| 6 | `1111` | `1111` | 30 | b1 holds |
| 7 | `1111` | `1111` | 30 | b1 holds |
| 8 | `0011` | `0011` | 30 | b2 witness |
| 9 | `1111` | `1111` | 30 | b1 holds |
| 10 | `1111` | `1111` | 30 | b1 holds |
| 11 | `1111` | `1111` | 30 | b1 holds |
| 12 | `1111` | `1111` | 30 | b1 holds |
| 13 | `0111` | `0111` | 30 | b1 witness |
| 14 | `0011` | `0011` | 30 | b2 witness |
| 15 | `1111` | `1111` | 30 | b1 holds |
| 16 | `1111` | `1111` | 30 | b1 holds |
| 17 | `1111` | `1111` | 30 | b1 holds |
| 18 | `1111` | `1111` | 30 | b1 holds |
| 19 | `0011` | `0011` | 30 | b2 witness |
| 20 | `1111` | `1111` | 30 | b1 holds |

## rers16-103

[problem103.pml](../case_studies/RERS/rers16/problem103.pml), [formula list](../case_studies/RERS/rers16/problem103.txt), [academic report](../case_studies/RERS/rers16/evrostos-report-problem103.txt).

| Formula | Reference | Result | Seconds per bit | Evidence |
| ---: | --- | --- | ---: | --- |
| 1 | `1111` | `1111` | 30 | b1 holds |
| 2 | `0011` | `0011` | 30 | b2 witness |
| 3 | `1111` | `1111` | 30 | b1 holds |
| 4 | `0111` | `0111` | 30 | b1 witness |
| 5 | `0111` | `0111` | 30 | b1 witness |
| 6 | `0011` | `0011` | 30 | b2 witness |
| 7 | `0011` | `0011` | 30 | b2 witness |
| 8 | `0011` | `0011` | 300 | b2 witness |
| 9 | `0011` | `0011` | 30 | b2 witness |
| 10 | `1111` | `1111` | 30 | b1 holds |
| 11 | `0011` | `0011` | 30 | b2 witness |
| 12 | `1111` | `1111` | 30 | b1 holds |
| 13 | `1111` | `1111` | 30 | b1 holds |
| 14 | `0011` | `0011` | 30 | b2 witness |
| 15 | `0111` | `0111` | 30 | b1 witness |
| 16 | `0011` | `0011` | 30 | b2 witness |
| 17 | `1111` | `1111` | 30 | b1 holds |
| 18 | `1111` | `1111` | 30 | b1 holds |
| 19 | `1111` | `1111` | 30 | b1 holds |
| 20 | `0111` | `0111` | 30 | b1 witness |

## rers16-104

[problem104.pml](../case_studies/RERS/rers16/problem104.pml), [formula list](../case_studies/RERS/rers16/problem104.txt), [academic report](../case_studies/RERS/rers16/evrostos-report-problem104.txt).

| Formula | Reference | Result | Seconds per bit | Evidence |
| ---: | --- | --- | ---: | --- |
| 1 | `0001` | `0001` | 300 | b3 witness |
| 2 | `0011` | `{0001, 0011}` | 300 | b2 witness · b3 search (depth) |
| 3 | `1111` | `1111` | 30 | b1 holds |
| 4 | `1111` | `1111` | 30 | b1 holds |
| 5 | `1111` | `1111` | 30 | b1 holds |
| 6 | `0111` | `0111` | 30 | b1 witness |
| 7 | `0011` | `{0001, 0011}` | 300 | b2 witness · b3 search (depth) |
| 8 | `1111` | `1111` | 300 | b1 holds |
| 9 | `1111` | `1111` | 30 | b3, b2 search (deadline) |
| 10 | `1111` | `1111` | 30 | b1 holds |
| 11 | `1111` | `1111` | 30 | b1 holds |
| 12 | `0011` | `{0001, 0011}` | 300 | b2 witness · b3 search (depth) |
| 13 | `0111` | `0111` | 30 | b1 witness |
| 14 | `0111` | `0111` | 30 | b1 witness |
| 15 | `0001` | `0001` | 30 | b3 witness |
| 16 | `0011` | `{0001, 0011, 0111}` | 300 | b1 witness · b3 search (depth) · b2 search (deadline) |
| 17 | `1111` | `1111` | 30 | b1 holds |
| 18 | `1111` | `1111` | 30 | b1 holds |
| 19 | `1111` | `1111` | 30 | b1 holds |
| 20 | `1111` | `1111` | 30 | b1 holds |

## rers16-105

[problem105.pml](../case_studies/RERS/rers16/problem105.pml), [formula list](../case_studies/RERS/rers16/problem105.txt), [academic report](../case_studies/RERS/rers16/evrostos-report-problem105.txt).

| Formula | Reference | Result | Seconds per bit | Evidence |
| ---: | --- | --- | ---: | --- |
| 1 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 2 | `0011` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 3 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 4 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 5 | `0111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 6 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 7 | `0011` | `{0001, 0011}` | 300 | b2 witness · b3 search (memory) |
| 8 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 9 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 10 | `0111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 11 | `0111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 12 | `0011` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 13 | `0011` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 14 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 15 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 16 | `0111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 17 | `0011` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 18 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 19 | `0011` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 20 | `0111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |

## rers17-101

[problem101.pml](../case_studies/RERS/rers17/problem101.pml), [formula list](../case_studies/RERS/rers17/problem101.txt), [academic report](../case_studies/RERS/rers17/evrostos-report-problem101.txt).

| Formula | Reference | Result | Seconds per bit | Evidence |
| ---: | --- | --- | ---: | --- |
| 1 | `0111` | `0111` | 300 | b1 witness |
| 2 | `1111` | `1111` | 30 | b1 holds |
| 3 | `0001` | `0001` | 300 | b3 witness |
| 4 | `1111` | `1111` | 30 | b1 holds |
| 5 | `0011` | `{0001, 0011}` | 300 | b2 witness · b3 search (depth) |
| 6 | `0011` | `{0001, 0011}` | 300 | b2 witness · b3 search (depth) |
| 7 | `1111` | `1111` | 30 | b1 holds |
| 8 | `0001` | `0001` | 30 | b3 witness |
| 9 | `0001` | `0001` | 30 | b3 witness |
| 10 | `0011` | `{0001, 0011}` | 300 | b2 witness · b3 search (depth) |
| 11 | `0011` | `{0001, 0011}` | 300 | b2 witness · b3 search (depth) |
| 12 | `0011` | `{0001, 0011}` | 300 | b2 witness · b3 search (depth) |
| 13 | `1111` | `1111` | 30 | b1 holds |
| 14 | `0111` | `0111` | 30 | b1 witness |
| 15 | `0001` | `0001` | 300 | b3 witness |
| 16 | `1111` | `1111` | 30 | b1 holds |
| 17 | `0011` | `0011` | 300 | b2 witness |
| 18 | `1111` | `1111` | 30 | b1 holds |
| 19 | `0011` | `0011` | 300 | b2 witness |
| 20 | `1111` | `1111` | 30 | b1 holds |

## rers17-102

[problem102.pml](../case_studies/RERS/rers17/problem102.pml), [formula list](../case_studies/RERS/rers17/problem102.txt), [academic report](../case_studies/RERS/rers17/evrostos-report-problem102.txt).

| Formula | Reference | Result | Seconds per bit | Evidence |
| ---: | --- | --- | ---: | --- |
| 1 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 2 | `0011` | `{0001, 0011}` | 300 | b2 witness · b3 search (memory) |
| 3 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 4 | `0001` | `0001` | 300 | b3 witness |
| 5 | `0111` | `{0001, 0011, 0111}` | 300 | b1 witness · b3, b2 search (memory) |
| 6 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (depth, memory) |
| 7 | `0111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 8 | `0111` | `{0001, 0011, 0111}` | 300 | b1 witness · b3, b2 search (memory) |
| 9 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (depth, memory) |
| 10 | `0011` | `{0001, 0011, 0111}` | 300 | b1 witness · b3, b2 search (memory) |
| 11 | `0011` | `{0001, 0011}` | 300 | b2 witness · b3 search (memory) |
| 12 | `0011` | `{0001, 0011, 0111}` | 300 | b1 witness · b3, b2 search (memory) |
| 13 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 14 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 15 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 16 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 17 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 18 | `0011` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 19 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 20 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |

## rers19-101

[problem101.pml](../case_studies/RERS/rers19/problem101.pml), [formula list](../case_studies/RERS/rers19/problem101.txt), [academic report](../case_studies/RERS/rers19/evrostos-report-problem101.txt).

| Formula | Reference | Result | Seconds per bit | Evidence |
| ---: | --- | --- | ---: | --- |
| 1 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (depth, memory) |
| 2 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3 search (depth, memory) · b2, b1 search (memory) |
| 3 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 4 | `0011` | `{0001, 0011}` | 300 | b2 witness · b3 search (memory) |
| 5 | `0000` | `0000` | 30 | b4 witness |
| 6 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3 search (depth, memory) · b2, b1 search (memory) |
| 7 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3 search (depth, memory) · b2, b1 search (memory) |
| 8 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3 search (depth, memory) · b2, b1 search (memory) |
| 9 | `0011` | `{0001, 0011, 0111}` | 300 | b1 witness · b3 search (depth, memory) · b2 search (memory) |
| 10 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (memory) |
| 11 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (depth, memory) |
| 12 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3 search (memory) · b2, b1 search (depth, memory) |
| 13 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (depth, memory) |
| 14 | `0011` | `{0001, 0011, 0111}` | 300 | b1 witness · b3, b2 search (depth, memory) |
| 15 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3 search (depth, memory) · b2, b1 search (memory) |
| 16 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3 search (depth, memory) · b2, b1 search (memory) |
| 17 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (depth, memory) |
| 18 | `0000` | `0000` | 30 | b4 witness |
| 19 | `0000` | `0000` | 30 | b4 witness |
| 20 | `1111` | `{0001, 0011, 0111, 1111}` | 300 | b3, b2, b1 search (depth, memory) |

## NuSMV phase timings

The following measurements explain two baseline timeouts. Each bit had a
300-second deadline and repeated the model checks. Reading and building
either model took under 0.2 seconds. Times below are elapsed seconds between
NuSMV command markers. A dash means the deadline expired before the phase
started. Other tests shared the machine during the first AAC bit.

| Model and formula | Bit | `check_fsm` | LTL `FALSE` | Selected property | Outcome |
| --- | --- | ---: | ---: | ---: | --- |
| Original AAC 8 | b4 | 206.42 | 93.15 | — | Deadline during fair-execution check |
| Original AAC 8 | b3 | 136.83 | 122.28 | 40.69 | Deadline during property check |
| Original AAC 8 | b2 | 136.43 | 121.75 | 41.62 | Deadline during property check |
| Original AAC 8 | b1 | 137.86 | 124.68 | 37.25 | Deadline during property check |
| Telephone 1 | b4 | 273.59 | 8.73 | 0.05 | Holds |
| Telephone 1 | b3 | 284.05 | 8.81 | 6.79 | Deadline during property check |
| Telephone 1 | b2 | 275.99 | 8.45 | 15.21 | Deadline during property check |
| Telephone 1 | b1 | 277.65 | 9.13 | 12.87 | Deadline during property check |

For telephone formula 1, checking transition totality took 274–284 seconds
per bit. For AAC formula 8, at most 42 seconds remained for each property
check that started. The NuSMV adapter reuses completed totality and
fair-execution checks on the same [model snapshot](nusmv.md#checking-a-model).
