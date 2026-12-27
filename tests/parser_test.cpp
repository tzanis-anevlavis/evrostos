// SPDX-License-Identifier: GPL-3.0-or-later
#include "detail/parser.hpp"

#include <gtest/gtest.h>

namespace {
using namespace evrostos;
using namespace evrostos::detail;

// The same grammar must build two distinct kinds of trees. Check the actual
// operators and children against an explicit grouping in each language.
struct Binary {
    std::string robust;
    std::string ordinary;
    RltlOperator source;
    AssumptionOperator assumption;
    int rank;
};
constexpr auto implies = RltlOperator::implication;
const Binary binary[] = {
    {"=>", "->", implies, AssumptionOperator::implication, 1},
    {"|", "|", RltlOperator::disjunction, AssumptionOperator::disjunction, 2},
    {"&", "&", RltlOperator::conjunction, AssumptionOperator::conjunction, 3},
    {"rU", "U", RltlOperator::until, AssumptionOperator::until, 4},
    {"rR", "R", RltlOperator::release, AssumptionOperator::release, 4}
};

TEST(FormulaSyntax, AllBinaryPairs) {
    for (const auto& a : binary) {
        for (const auto& b : binary) {
            const auto r = "p " + a.robust + " q " + b.robust + " r";
            const auto l = "p " + a.ordinary + " q " + b.ordinary + " r";
            SCOPED_TRACE(r);
            if ((a.rank == 4) && (b.rank == 4)) {
                EXPECT_THROW((void)parse(r, {}), Failure);
                EXPECT_THROW((void)parse_assumption(l, {}), Failure);
                EXPECT_EQ(parse("(p " + a.robust + " q) " + b.robust + " r", {})->left->op, a.source);
                EXPECT_EQ(parse("p " + a.robust + " (q " + b.robust + " r)", {})->right->op, b.source);
                EXPECT_EQ(parse_assumption("(p " + a.ordinary + " q) " + b.ordinary + " r", {})->left->op,
                          a.assumption);
                EXPECT_EQ(parse_assumption("p " + a.ordinary + " (q " + b.ordinary + " r)", {})->right->op,
                          b.assumption);
                continue;
            }
            const bool left = (a.rank > b.rank) || ((a.rank == b.rank) && (a.source != implies));
            const auto& outer = left ? b : a;
            const auto& inner = left ? a : b;
            const auto src = parse(r, {});
            const auto ltl = parse_assumption(l, {});
            ASSERT_EQ(src->op, outer.source);
            ASSERT_EQ(ltl->op, outer.assumption);
            EXPECT_EQ((left ? src->left : src->right)->op, inner.source);
            EXPECT_EQ((left ? ltl->left : ltl->right)->op, inner.assumption);
            EXPECT_EQ((left ? src->right : src->left)->atom, left ? "r" : "p");
            EXPECT_EQ((left ? ltl->right : ltl->left)->atom, left ? "r" : "p");
        }
    }
}

// Prefixes bind before every binary operator. A Boolean connective separates temporal pairs.
TEST(FormulaSyntax, PrefixesAndSeparatedTemporalPairs) {
    for (const auto& op : binary) {
        const auto r = parse("!rG rX rF p " + op.robust + " !q", {});
        const auto l = parse_assumption("!G X F p " + op.ordinary + " !q", {});
        ASSERT_EQ(r->op, op.source);
        ASSERT_EQ(l->op, op.assumption);
        ASSERT_EQ(r->left->op, RltlOperator::negation);
        ASSERT_EQ(l->left->op, AssumptionOperator::negation);
        EXPECT_EQ(r->left->left->op, RltlOperator::always);
        EXPECT_EQ(l->left->left->op, AssumptionOperator::always);
        EXPECT_EQ(r->right->op, RltlOperator::negation);
        EXPECT_EQ(l->right->op, AssumptionOperator::negation);
    }
    EXPECT_EQ(parse("p rU q & r rR s", {})->op, RltlOperator::conjunction);
    EXPECT_EQ(parse_assumption("p U q & r R s", {})->op, AssumptionOperator::conjunction);
}

// Keywords are language-specific and occupy a complete identifier.
TEST(FormulaSyntax, TokenVocabulariesAndConstantsAreSeparate) {
    for (const auto* s : {"GFReady", "rGp", "terminal", "G1", "true2"}) {
        EXPECT_EQ(parse_assumption(s, {})->atom, s);
        EXPECT_EQ(parse(s, {})->atom, s);
    }
    for (const auto* s : {"X", "F", "G", "U", "R", "true", "false"}) {
        EXPECT_EQ(parse(s, {})->atom, s);
    }
    const auto l = parse_assumption("G F terminal -> true | false", {});
    ASSERT_EQ(l->op, AssumptionOperator::implication);
    EXPECT_EQ(l->left->left->left->atom, "terminal");
    EXPECT_EQ(l->right->left->op, AssumptionOperator::truth);
    EXPECT_EQ(l->right->right->op, AssumptionOperator::falsity);
    for (const auto* s : {"", "p => q", "rG p", "rF", "rU", "p q", "p ->", "U", "true!"}) {
        EXPECT_THROW((void)parse_assumption(s, {}), Failure) << s;
    }
    EXPECT_THROW((void)parse("p -> q", {}), Failure);
}

// The right spine fits exactly at 256 nodes, including the final atom.
TEST(FormulaSyntax, ImplicationChainsUseBoundedSpace) {
    std::string r = "p", l = "p";
    for (std::size_t i = 1; i < max_formula_depth; ++i) {
        r += " => p";
        l += " -> p";
    }
    EXPECT_EQ(parse(r, {})->height, max_formula_depth);
    EXPECT_EQ(parse_assumption(l, {})->height, max_formula_depth);
    const auto too_deep = Evrostos{}.translate(r + " => p");
    ASSERT_TRUE(std::holds_alternative<Diagnostic>(too_deep));
    EXPECT_EQ(std::get<Diagnostic>(too_deep).code, DiagnosticCode::depth_limit);
    EXPECT_THROW((void)parse_assumption(l + " -> p", {}), Failure);
    // A long flat chain must fail before exhausting the native call stack.
    std::string chain = "p";
    for (std::size_t i = 0; i < 20000; ++i) {
        chain += "=>p";
    }
    EXPECT_EQ(std::get<Diagnostic>(Evrostos{}.translate(chain)).code, DiagnosticCode::depth_limit);
}

// A grouping error and an exhausted resource budget have distinct diagnostics.
TEST(FormulaSyntax, AssumptionLimitsAndLocations) {
    const auto expect_error = [](const std::string& source, TranslationLimits limits,
                                 DiagnosticCode code, std::size_t offset) {
        try {
            (void)parse_assumption(source, limits);
            FAIL() << source;
        } catch (const Failure& failure) {
            EXPECT_EQ(failure.diagnostic.code, code);
            EXPECT_EQ(failure.diagnostic.offset, offset);
        }
    };
    EXPECT_EQ(parse_assumption("a -> b", {.max_input_bytes = 6, .max_parse_nodes = 3})->height, 2u);
    expect_error("a -> b", {.max_parse_nodes = 2}, DiagnosticCode::node_limit, 2);
    expect_error("a -> b", {.max_input_bytes = 5}, DiagnosticCode::input_limit, 5);
    expect_error("p U q R r", {}, DiagnosticCode::syntax_error, 6);
    const std::string open(max_formula_depth - 1, '(');
    const std::string close(max_formula_depth - 1, ')');
    EXPECT_EQ(parse_assumption(open + "a -> b & c" + close, {})->height, 3u);
    expect_error("(" + open + "p" + close + ")", {}, DiagnosticCode::depth_limit, max_formula_depth);
    expect_error(std::string(max_formula_depth, '!') + "p", {}, DiagnosticCode::depth_limit, max_formula_depth);
}

// Parentheses select which implication is the root inside a prefix expression.
TEST(FormulaSyntax, ExplicitGroupingInsideAlways) {
    const auto right = parse("rG (p => (q => r))", {});
    const auto left = parse("rG ((p => q) => r)", {});
    ASSERT_EQ(right->left->op, RltlOperator::implication);
    EXPECT_EQ(right->left->left->atom, "p");
    EXPECT_EQ(right->left->right->op, RltlOperator::implication);
    ASSERT_EQ(left->left->op, RltlOperator::implication);
    EXPECT_EQ(left->left->left->op, RltlOperator::implication);
    EXPECT_EQ(left->left->right->atom, "r");

    const auto nested = parse_assumption("p -> (a &\r\n b -> c) | q", {});
    ASSERT_EQ(nested->op, AssumptionOperator::implication);
    ASSERT_EQ(nested->right->op, AssumptionOperator::disjunction);
    const auto& inner = nested->right->left;
    ASSERT_EQ(inner->op, AssumptionOperator::implication);
    EXPECT_EQ(inner->left->op, AssumptionOperator::conjunction);
    EXPECT_EQ(inner->right->atom, "c");
}

// A rejected chain points to the second temporal operator and produces no evidence.
TEST(FormulaSyntax, TemporalChainStopsBeforeVerification) {
    int calls = 0;
    const auto result = Evrostos{}.verify("p rU q\r\n  rR r", [&](auto, const auto&) {
        ++calls;
        return backends::CheckOutcome::holds;
    });
    const auto& diagnostic = std::get<Diagnostic>(result);
    EXPECT_EQ(diagnostic.code, DiagnosticCode::syntax_error);
    EXPECT_EQ(diagnostic.line, 2u);
    EXPECT_EQ(diagnostic.column, 3u);
    EXPECT_EQ(diagnostic.offset, 10u);
    EXPECT_EQ(calls, 0);
}

} // namespace
