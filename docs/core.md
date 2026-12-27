# C++ translation and verification API

Link `evrostos::core` (CMake target `evrostos_core`) and include
`evrostos.hpp`. `Evrostos::translate` returns four LTL syntax trees.
`Evrostos::verify` checks them through a caller-supplied LTL checker and
returns a robust value or bounds on that value. [Verification API](verification.md).

## Translation API

```cpp
#include "evrostos.hpp"

evrostos::Evrostos core;
auto result = core.translate("!((rG p) => (rG q))");

if (const auto* error = std::get_if<evrostos::Diagnostic>(&result)) {
    // Handle error->code, message, offset, line, and column.
} else {
    const auto& translation = std::get<evrostos::Translation>(result);
    const auto& strongest = translation.bits[0]; // b1
    const auto& weakest = translation.bits[3];   // b4
    // Inspect operators and children through the immutable LTL nodes.
}
```

The roots represent bits `b1` through `b4`, strongest to weakest. Translation
supports all [operators](semantics.md#translation-rules), including nested
implications, without fragment-specific optimizations. The
[grammar](semantics.md#input-grammar) defines identifiers,
precedence, and associativity. Numeric truth constants are unsupported.

Each LTL node has an operator, an atom name, and up to two children. Atoms have
names and no children; unary operators use the left child, binary operators both.
Nodes are immutable and reference-counted. Results own their nodes and outlive
the input string and `Evrostos` instance. Repeated subexpressions and implication
suffixes share nodes within each translation, forming a directed acyclic graph
(DAG). No global cache or mutable instance state is used; calls on the same
instance can run concurrently.

## Diagnostics and bounds

Syntax and resource-limit failures return `Diagnostic`:

| Code | Meaning |
| --- | --- |
| `syntax_error` | Invalid token, missing operand/parenthesis, or trailing input |
| `input_limit` | Source byte length exceeds the configured limit |
| `depth_limit` | Syntactic nesting or parsed AST height exceeds the fixed bound |
| `node_limit` | Parsed-node or unique-LTL-node budget exceeded |

Offsets are zero-based byte positions; EOF may equal the input length. Lines
and byte columns are one-based. CRLF, CR, and LF each count as one newline;
a tab counts as one byte.

`TranslationLimits` sets budgets for input bytes (default 1 MiB), parsed nodes
(100,000), and unique LTL nodes (1,000,000). Applications can lower these budgets.
Prefix and parenthesis nesting and AST height are each capped at 256,
counting the final atom. Binary chains use an explicit operator stack.
Their resulting trees must satisfy the same height limit. Allocation failures
such as `std::bad_alloc` propagate as exceptions. A call returns either a complete
`Translation` or a `Diagnostic`.

Translation operates entirely in memory. To use the resulting trees, pass them
to a [formula printer](serialization.md) or a native checker adapter. The
[SPIN](spin.md) and [NuSMV](nusmv.md) adapters link separately as
`evrostos::spin` and `evrostos::nusmv`.

## Build and test locally

Requires C++20 and CMake 3.20+. Tests use GoogleTest 1.18.0 and Python 3.10+
(standard library only). CMake downloads the checksum-pinned GoogleTest source
into the build directory at first configuration; an
[offline source override](../tests/semantics/README.md#c-unit-tests) is available.

```sh
cmake -S . -B build/core-debug -DCMAKE_BUILD_TYPE=Debug
cmake --build build/core-debug --parallel
ctest --test-dir build/core-debug --output-on-failure
```

For a library-only build, disable tests. This configuration requires only
CMake and a C++20 compiler.

```sh
cmake -S . -B build/core-only -DBUILD_TESTING=OFF
cmake --build build/core-only --parallel
```

Address/undefined-behavior sanitizer checks with Clang or GCC:

```sh
cmake -S . -B build/core-sanitize -DCMAKE_BUILD_TYPE=Debug -DEVROSTOS_ENABLE_SANITIZERS=ON
cmake --build build/core-sanitize --parallel
ctest --test-dir build/core-sanitize --output-on-failure
```

The [test guide](../tests/semantics/README.md) describes the independent rLTL
evaluator and the checks on the translated and serialized formulas.
