// SPDX-License-Identifier: GPL-3.0-or-later
// Compare the actual CLI translation boundary without model-checker time.
#include "cli/lean_translator.hpp"

#include <chrono>
#include <iostream>
#include <map>
#include <stdexcept>

namespace {

// Each implementation interns equal nodes. A bijection checks the sharing
// pattern as well as the ordered trees, without unfolding implication chains.
class Comparison {
public:
    bool equal(const evrostos::SharedPtrLtlNode& a, const evrostos::SharedPtrLtlNode& b) {
        if ((a == nullptr) || (b == nullptr)) {
            return a == b;
        }
        if (forward_.contains(a.get())) {
            return forward_.at(a.get()) == b.get();
        }
        if (reverse_.contains(b.get())) {
            return false;
        }
        forward_[a.get()] = b.get();
        reverse_[b.get()] = a.get();
        return (a->op() == b->op()) && (a->atom() == b->atom())
            && equal(a->left(), b->left()) && equal(a->right(), b->right());
    }

private:
    std::map<const evrostos::LtlNode*, const evrostos::LtlNode*> forward_, reverse_;
};

void limits(evrostos::cli::LeanTranslator& lean) {
    evrostos::TranslationLimits budget;
    budget.max_ltl_nodes = 5;
    // Lean sends seven nodes for rG p, of which only five are distinct.
    if (!std::holds_alternative<evrostos::Translation>(lean.translate("rG p", budget))) {
        throw std::runtime_error("incoming nodes consumed the unique-node budget");
    }
    budget.max_ltl_nodes = 4;
    if (std::get<evrostos::Diagnostic>(lean.translate("rG p", budget)).code
        != evrostos::DiagnosticCode::node_limit) {
        throw std::runtime_error("unique-node limit ignored");
    }
}

} // namespace

int main() {
    using Clock = std::chrono::steady_clock;
    evrostos::cli::LeanTranslator lean(std::chrono::seconds(30));
    std::size_t count = 0;
    Clock::duration cpp_time{}, lean_time{}, first{};
    std::string source;
    while (std::getline(std::cin, source)) {
        const auto start = Clock::now();
        const auto cpp = evrostos::Evrostos{}.translate(source);
        const auto middle = Clock::now();
        const auto result = lean.translate(source);
        const auto end = Clock::now();
        if (count == 0) {
            first = end - middle;
        }
        cpp_time += middle - start;
        lean_time += end - middle;
        Comparison comparison;
        for (std::size_t i = 0; i < 4; ++i) {
            if (!comparison.equal(std::get<evrostos::Translation>(cpp).bits[i],
                                  std::get<evrostos::Translation>(result).bits[i])) {
                std::cerr << "Mismatch on " << source << " bit " << i + 1 << '\n';
                return 1;
            }
        }
        ++count;
    }
    if (count == 0) {
        return 1;
    }
    using Milliseconds = std::chrono::duration<double, std::milli>;
    std::cout << count << " formulas, ms cpp " << Milliseconds(cpp_time).count()
              << " lean " << Milliseconds(lean_time).count() << " first " << Milliseconds(first).count() << '\n';
    limits(lean);
}
