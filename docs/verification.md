# rLTL verification

`Evrostos::verify` translates an rLTL formula once, checks its LTL bits through
a caller-supplied checker, and returns bounds on the model-level robust value.
It belongs to `evrostos::core` and has no dependency on SPIN or filesystem types.
`SpinBackend::verify` and `NuSmvBackend::verify` supply this scheduler with
native LTL queries and retain the evidence for each attempted bit.
See the [SPIN backend](spin.md) and [NuSMV backend](nusmv.md).

## CLI translation and checking

The CLI parses each source with the C++ parser. By default C++ builds the
four LTL roots. With [`--translator lean`](verify.md#choose-the-translator),
the CLI sends the parsed tree to Lean and validates the returned graph
before rebuilding the same immutable C++ node representation. A translation
failure ends that formula with an error before any checker call.

Both paths pass the ordered roots to the scheduler used by
`Evrostos::verify`. With `--bit`, the CLI instead submits just that root
and reports a single LTL outcome. Translator selection leaves the public
C++ API and the backend's execution conventions unchanged.

## Scheduling and evidence

The model-level value is the infimum over admitted executions, ordered as
`0000 < 0001 < 0011 < 0111 < 1111`. Bits are indexed `0..3` for `b1..b4`,
strongest to weakest. The scheduler checks `b4`, `b3`, `b2`, then `b1`:

- `holds` proves that bit and every weaker bit true.
- `violated` establishes that bit and every stronger bit false, ending the run.
- `inconclusive` and `execution_error` leave truth unresolved. Checking continues
  because a proof of a stronger bit can resolve a failed weaker query.

The scheduler attempts each bit at most once, even when bits share an LTL
root. The translator resolves implication before the checker aggregates
results across executions.

`Verification::lower_bound` and `upper_bound` delimit the legal robust values
consistent with completed evidence. `exact_value()` returns a `RobustValue` only
when the bounds coincide. `to_string` provides its four-bit spelling.

`RobustValue` names the five algebra elements without a numeric interpretation.
`less_equal` defines their order through the explicit chain above. `meet` returns
the greatest lower bound and `join` the least upper bound. Verification refines
its lower bound with `join` and its upper bound with `meet`.

`outcomes` stores actual checker outcomes in `b1..b4` order. An empty entry was
not checked; it is distinct from a failed query. Inference narrows the bounds
without replacing recorded failures or adding synthetic checker outcomes.

For example, an error on `b4`, a proof of `b3`, and a counterexample to `b2`
determine `0011`; `b1` is not checked and the `b4` error remains recorded.
If `b4` is inconclusive and `b3` is violated, the possible values are
`{0000, 0001}`.

## Core interface

```cpp
#include "evrostos.hpp"

evrostos::LtlChecker checker =
    [&](std::size_t bit, const evrostos::SharedPtrLtlNode& property) {
        // Check property on the fixed model, retaining any evidence under bit.
        return check_one_property(bit, property);
    };
auto result = evrostos::Evrostos{}.verify("rG p", checker);
```

The callback returns `backends::CheckOutcome` for the positive LTL AST. It must
use sound universal checking over the same model, atom interpretation, fairness,
and terminal-state conventions for every query. These conditions give the bit
ordering used for inference. The scheduler does not independently validate a
checker's evidence or detect model changes.

`VerificationResult` contains either `Verification` or a translation `Diagnostic`.
An empty callback throws `std::invalid_argument` before translation. With a valid
callback, syntax and translation-limit failures invoke no checker. The optional
third argument supplies `TranslationLimits`. An invalid outcome enum also throws
`std::invalid_argument`; callback exceptions and allocation failures propagate.
Operational checker failures are returned as outcomes to retain completed
evidence. The callback is invoked synchronously and is not retained.

## Native backends

The [SPIN](spin.md#api) and [NuSMV](nusmv.md#checking-a-model) adapters expose
the same five-valued summary and retain the native evidence for each attempted
bit. They differ in which executions they check. SPIN extends a deadlock by
repeating its final state and uses no weak fairness. NuSMV checks fair
infinite executions from initial states. Models with deadlocks can therefore
give different results.

## Tests

Core tests enumerate all 256 four-query outcome sequences and compare the
computed bounds with an independent filter over the five legal values. They
also check scheduling, root identity and bit mapping, translation diagnostics,
callback errors, and concurrent calls without a model checker.
Algebra tests cover all 25 ordered pairs and the bounded distributive lattice
laws over all five elements, including every triple for associativity and
distributivity.
