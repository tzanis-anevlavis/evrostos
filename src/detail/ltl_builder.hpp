// SPDX-License-Identifier: GPL-3.0-or-later
#pragma once

#include "rltl.hpp"
#include <map>
#include <tuple>

namespace evrostos::detail {

// Reuse structurally identical LTL nodes within each translation.
// Shared suffixes and operand nodes avoid exponential expansion of the LTL AST.
class LtlBuilder {
public:
    LtlBuilder(std::string_view source, std::size_t limit) : source_(source), limit_(limit) {}

    SharedPtrLtlNode make(LtlOperator op, std::size_t offset, SharedPtrLtlNode left = {},
                      SharedPtrLtlNode right = {}, std::string atom = {}) {
        auto key = std::make_tuple(op, atom, left, right);
        if (const auto found = nodes_.find(key); found != nodes_.end()) {
            return found->second;
        }
        if (nodes_.size() >= limit_) {
            fail(DiagnosticCode::node_limit, "LTL node limit exceeded", source_, offset);
        }
        SharedPtrLtlNode result(new LtlNode(op, std::move(atom), std::move(left), std::move(right)));
        nodes_.emplace(std::move(key), result);
        return result;
    }

private:
    std::string_view source_;
    std::size_t limit_;
    std::map<std::tuple<LtlOperator, std::string, SharedPtrLtlNode, SharedPtrLtlNode>, SharedPtrLtlNode> nodes_;
};

} // namespace evrostos::detail
