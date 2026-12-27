// SPDX-License-Identifier: GPL-3.0-or-later
#pragma once

#include "rltl.hpp"

namespace evrostos::detail {

// Bound both prefix/parenthesis nesting and AST height. Flat binary chains
// can deepen a tree even when the parser processes them iteratively.
inline constexpr std::size_t max_formula_depth = 256;

[[nodiscard]] SharedPtrRltlNode parse(std::string_view source, const TranslationLimits& limits);

// Ordinary assumptions have Boolean constants and source locations. Their
// trees are distinct from both robust inputs and translated LTL graphs.
enum class AssumptionOperator {
    atom, truth, falsity, negation, conjunction, disjunction, implication,
    next, eventually, always, until, release
};

struct AssumptionNode;
using SharedPtrAssumptionNode = std::shared_ptr<const AssumptionNode>;
struct AssumptionNode {
    AssumptionOperator op;
    std::string atom;
    SharedPtrAssumptionNode left;
    SharedPtrAssumptionNode right;
    std::size_t offset;
    std::size_t height;
};

[[nodiscard]] SharedPtrAssumptionNode parse_assumption(std::string_view source, const TranslationLimits& limits);

} // namespace evrostos::detail
