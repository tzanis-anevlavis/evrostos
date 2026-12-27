# rLTL translation semantics

The C++ and Lean translators implement the full rules for the grammar below,
including unrestricted nesting of implication.

## Values and bit order

Truth values form the chain `0000 < 0001 < 0011 < 0111 < 1111`.
Bits `(b1,b2,b3,b4)` run strongest to weakest, with `b1 <= b2 <= b3 <= b4`.
Arrays and serialized translations keep this order regardless of checking order.

At each position of an infinite trace, an atom is `1111` when true and `0000`
otherwise. Conjunction and disjunction take the minimum and maximum on the chain.
Robust negation maps `1111` to `0000` and every other value to `1111`;
it is neither bitwise complement nor an involution (`!!a` need not equal `a`).
Robust implication `a => b` is `1111` when `a <= b`, and `b` otherwise.

For `rG p`, the bits ask successively weaker questions about an execution.

| Value | Occurrences of `p` |
| --- | --- |
| `1111` | True at every position |
| `0111` | False at least once, but true from some position onward |
| `0011` | Both true and false infinitely often |
| `0001` | True at least once, but only finitely often |
| `0000` | Never true |

## Translation rules

Let `Ai = Ti(phi)` and `Bi = Ti(psi)`. Outputs use ordinary LTL (`->` is Boolean
implication). At each trace position, `Ti` is true exactly when bit `i` of the
rLTL value is 1.

| rLTL input | T1 | T2 | T3 | T4 |
| --- | --- | --- | --- | --- |
| `p` | `p` | `p` | `p` | `p` |
| `phi & psi` | `A1 & B1` | `A2 & B2` | `A3 & B3` | `A4 & B4` |
| `phi \| psi` | `A1 \| B1` | `A2 \| B2` | `A3 \| B3` | `A4 \| B4` |
| `!phi` | `!A1` | `!A1` | `!A1` | `!A1` |
| `phi => psi` | `(A1 -> B1) & C2` | `(A2 -> B2) & C3` | `(A3 -> B3) & C4` | `A4 -> B4` |
| `rX phi` | `X A1` | `X A2` | `X A3` | `X A4` |
| `rF phi` | `F A1` | `F A2` | `F A3` | `F A4` |
| `rG phi` | `G A1` | `F G A2` | `G F A3` | `F A4` |
| `phi rU psi` | `A1 U B1` | `A2 U B2` | `A3 U B3` | `A4 U B4` |
| `phi rR psi` | `A1 R B1` | `F A2 \| F G B2` | `F A3 \| G F B3` | `F A4 \| F B4` |

For implication, `C4 = A4 -> B4` and `Ci = (Ai -> Bi) & C(i+1)` for
`i = 3,2,1`: each bit conjoins the implications from `i` through 4.
Robust release `phi rR psi` and `!(!phi rU !psi)` are semantically distinct.

Section 4, Table 2 gives the translation rules. Lemma 4.1 establishes that
evaluating each LTL formula yields the corresponding bit of the rLTL value.
[Anevlavis et al., *Being Correct Is Not Enough*](https://doi.org/10.1145/3491216)
([open-access version](https://arxiv.org/abs/2102.11991v2)).

## Correspondence with word semantics

The [Lean valuation](../formal/Evrostos/Semantics.lean) defines rLTL directly
on infinite words, independently of the translation table. For example,
`rG` takes the infimum, limit inferior, limit superior and supremum of the
respective bit sequences. These four conditions give the `G`, `F G`, `G F`
and `F` projections above. For release, the same aggregation applies to
the join of the right operand at each position and the supremum of the
left operand strictly before that position.

[Translation correctness](../formal/README.md#translation-correctness)
relates this valuation to Lasso's LTL satisfaction relation by structural
induction. Applying the theorem to a suffix gives the equivalence at any
position. The [C++ comparison](../tests/semantics/README.md#differential-testing-against-lean)
checks ordered trees on concrete inputs.

## System-level result and early termination

The model-level value is the infimum of the formula's values over admissible
infinite executions. Universal model checking of each `Ti` yields its bits.

Since a false bit makes all stronger bits false, verification can stop at the
first counterexample. The [verification API](verification.md#scheduling-and-evidence)
defines the bounds returned when a check is inconclusive.

Implication is translated before aggregation, preserving the relationship
between its operands on each execution. Aggregating operand values separately
loses this relationship. Trace, fairness, and deadlock conventions determine
the admissible executions; equivalent conventions are needed for cross-backend
comparisons. The infimum of an empty execution set is `1111`.

## Implication optimizations

Pointwise `Ai -> Bi` is valid when the antecedent is Boolean-valued. Absence of
`rG` and `rR` suffices: the antecedent is then either `0000` (all implications
are true) or `1111` (the result is `B`). The core efficient fragment restricts
every implication's antecedent this way. The extended fragment also permits
one unrestricted outermost implication with operands in the core fragment.

For that outermost implication, the algorithm in Section 6 checks the queries
`Qi = Ai -> Bi` from weakest to strongest. When it reaches `Qi`, all weaker queries have been proved
true, so checking `Qi` equals checking the suffix conjunction defining `Ti`.
The raw query vector can be an invalid truth value, making this shortcut
unsuitable for a subformula whose enclosing operator needs semantic bits.
Its correctness depends on the fragment restrictions above.
See Definition 9, Algorithm 1, and Section 6 of
[Anevlavis et al.](https://arxiv.org/abs/2102.11991v2).

Both translators use the full implication rule. Shared nodes keep the graph
compact even when [text expansion is large](core.md#diagnostics-and-bounds).

The archived Java translator's default visitor used pointwise implication. This
agrees with robust implication when the antecedent is Boolean-valued, but can
produce invalid bits for unrestricted nested implications. For example, on a
trace where `rG p = 0111` and `rG q = 0000`, `(rG p) => (rG q)` has value
`0000`, while the Java visitor produces query bits `1000`. Negating those bits
then gives the wrong result. The Java optimized visitor handles implication
with ordered operands, but does not support `rU` or `rR`. Optional differential
tests compare both archived visitors with the C++ translation and direct rLTL
evaluation. The Java implementations are test references, not part of the
runtime.

## Archived Java comparison

The optional Java differential suite uses sources extracted from Git history
and is disabled by default. Run it with `EVROSTOS_ENABLE_JAVA_DIFFERENTIAL_TESTS`
as described in [the test instructions](../tests/semantics/README.md#archived-java-comparison).

## Input grammar

The C++ API and CLI parse rLTL queries before translation. Both translators
and both checkers receive the same grouping. The internal parser for
ordinary LTL assumptions uses these rules with distinct operators and
Boolean semantics. The CLI accepts rLTL queries and native model files.

| Binding, strongest first | rLTL | Ordinary LTL | Grouping |
| --- | --- | --- | --- |
| Prefix | `!`, `rX`, `rF`, `rG` | `!`, `X`, `F`, `G` | Apply to the next prefix expression or primary |
| Until, release | `rU`, `rR` | `U`, `R` | Parenthesize chains |
| Conjunction | `&` | `&` | Left |
| Disjunction | `\|` | `\|` | Left |
| Implication | `=>` | `->` | Right |

```text
expression  := implication EOF
implication := disjunction ("=>" implication)?
disjunction := conjunction ("|" conjunction)*
conjunction := temporal ("&" temporal)*
temporal    := unary (("rU" | "rR") unary)?
unary       := ("!" | "rF" | "rG" | "rX") unary | primary
primary     := IDENTIFIER | "(" implication ")"
IDENTIFIER  := [A-Za-z][A-Za-z0-9]*
```

Whitespace is space, tab, CR, or LF. Read identifiers as whole words.
For example, `rGp` is an identifier and `rG p` is an operator application.
The five robust temporal keywords cannot be identifiers. Translation
preserves spelling. Define model predicates as Boolean symbols before
referring to them in a query.

Ordinary LTL uses the tokens in the table and accepts the Boolean constants
`true` and `false` as primaries. It reserves `X`, `F`, `G`, `U` and `R` and
rejects the five robust temporal keywords. In rLTL, the ordinary temporal
keywords and `true` and `false` are identifiers. The name `terminal` parses
as an atom in both languages.

### Grouping examples

| Formula | Interpretation |
| --- | --- |
| `p & q => r` | `(p & q) => r` |
| `p => q \| r` | `p => (q \| r)` |
| `p => q => r` | `p => (q => r)` |
| `p => q & r => s` | `p => ((q & r) => s)` |

By residuation, `p => (q => r)` and `(p & q) => r` have the same robust
value. Explicitly grouping `(p => q) => r` can change that value.

Until and release have equal precedence and no implicit association.
Grouping determines which subformula each temporal operator constrains
and can change the result. For repeated or mixed chains, the parser
reports a syntax error at the second operator. For example, write
`(p rU q) rR r` or `p rU (q rR r)`. A Boolean connective separates the
temporal expressions in `p rU q & r rR s`, so no parentheses are required.
