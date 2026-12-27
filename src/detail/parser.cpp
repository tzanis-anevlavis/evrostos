// SPDX-License-Identifier: GPL-3.0-or-later
#include "parser.hpp"

#include <algorithm>
#include <stdexcept>
#include <type_traits>
#include <vector>

namespace evrostos::detail {
namespace {

enum class TokenKind {
    end, atom, left_paren, right_paren, negation, conjunction, disjunction,
    implication, next, eventually, always, until, release
};

struct Token {
    TokenKind kind;
    std::string_view text;
    std::size_t offset;
};

bool letter(char c) { return ((c >= 'a') && (c <= 'z')) || ((c >= 'A') && (c <= 'Z')); }
bool digit(char c) { return (c >= '0') && (c <= '9'); }
bool space(char c) { return (c == ' ') || (c == '\t') || (c == '\r') || (c == '\n'); }

// Prefix operators and a single until/release bind above the Boolean level.
int precedence(TokenKind kind) {
    switch (kind) {
    case TokenKind::implication: return 1;
    case TokenKind::disjunction: return 2;
    case TokenKind::conjunction: return 3;
    default: return 0;
    }
}

bool temporal(TokenKind kind) {
    return (kind == TokenKind::until) || (kind == TokenKind::release);
}

// Whole-word matching keeps names such as rGp and G1 available as atoms.
TokenKind temporal_keyword(std::string_view word) {
    if (word.size() == 1) {
        switch (word.front()) {
        case 'X': return TokenKind::next;
        case 'F': return TokenKind::eventually;
        case 'G': return TokenKind::always;
        case 'U': return TokenKind::until;
        case 'R': return TokenKind::release;
        }
    }
    return TokenKind::atom;
}

template<class Operator>
Operator operation(TokenKind kind) {
    switch (kind) {
    case TokenKind::negation: return Operator::negation;
    case TokenKind::conjunction: return Operator::conjunction;
    case TokenKind::disjunction: return Operator::disjunction;
    case TokenKind::implication: return Operator::implication;
    case TokenKind::next: return Operator::next;
    case TokenKind::eventually: return Operator::eventually;
    case TokenKind::always: return Operator::always;
    case TokenKind::until: return Operator::until;
    case TokenKind::release: return Operator::release;
    default: throw std::logic_error("token is not a formula operator");
    }
}

template<class Node>
class Parser {
    using SharedPtrNode = std::shared_ptr<const Node>;
    using Operator = decltype(Node::op);
    static constexpr bool robust = std::is_same_v<Node, RltlNode>;

public:
    Parser(std::string_view source, const TranslationLimits& limits)
        : source_(source), limits_(limits) {
        if (source.size() > limits.max_input_bytes) {
            fail(DiagnosticCode::input_limit, "formula input byte limit exceeded", source, limits.max_input_bytes);
        }
        advance();
    }

    SharedPtrNode run() {
        auto result = expression(0);
        if (token_.kind != TokenKind::end) {
            syntax("expected end of formula", token_.offset);
        }
        return result;
    }

private:
    [[noreturn]] void syntax(std::string message, std::size_t offset) const {
        fail(DiagnosticCode::syntax_error, std::move(message), source_, offset);
    }

    void advance() {
        while ((cursor_ < source_.size()) && space(source_[cursor_])) {
            ++cursor_;
        }
        const auto start = cursor_;
        if (start == source_.size()) {
            token_ = {TokenKind::end, {}, start};
            return;
        }
        const char c = source_[cursor_++];
        TokenKind kind;
        if (letter(c)) {
            while ((cursor_ < source_.size()) && (letter(source_[cursor_]) || digit(source_[cursor_]))) {
                ++cursor_;
            }
            const auto word = source_.substr(start, cursor_ - start);
            if ((word.size() == 2) && (word.front() == 'r')) {
                kind = temporal_keyword(word.substr(1));
                if (!robust && (kind != TokenKind::atom)) {
                    syntax("robust operator in an ordinary LTL assumption", start);
                }
            } else {
                kind = robust ? TokenKind::atom : temporal_keyword(word);
            }
        } else {
            switch (c) {
            case '(': kind = TokenKind::left_paren; break;
            case ')': kind = TokenKind::right_paren; break;
            case '!': kind = TokenKind::negation; break;
            case '&': kind = TokenKind::conjunction; break;
            case '|': kind = TokenKind::disjunction; break;
            case '=': case '-':
                if ((c != (robust ? '=' : '-')) || (cursor_ == source_.size())
                    || (source_[cursor_] != '>')) {
                    syntax(robust ? "expected '=>'" : "expected '->'", start);
                }
                ++cursor_;
                kind = TokenKind::implication;
                break;
            default: syntax("unexpected character in formula", start);
            }
        }
        token_ = {kind, source_.substr(start, cursor_ - start), start};
    }

    SharedPtrNode node(Operator op, std::size_t offset, SharedPtrNode left = {},
                       SharedPtrNode right = {}, std::string atom = {}) {
        const auto height = 1 + std::max(left ? left->height : 0, right ? right->height : 0);
        if (height > max_formula_depth) {
            fail(DiagnosticCode::depth_limit, "formula AST depth exceeds 256", source_, offset);
        }
        if (nodes_ >= limits_.max_parse_nodes) {
            fail(DiagnosticCode::node_limit, robust ? "rLTL node limit exceeded" : "LTL node limit exceeded",
                 source_, offset);
        }
        ++nodes_;
        return std::make_shared<const Node>(Node{
            op, std::move(atom), std::move(left), std::move(right), offset, height});
    }

    [[noreturn]] void temporal_chain(Token op) const {
        const auto first = std::string(op.text);
        const auto second = std::string(token_.text);
        syntax("parenthesize chained temporal operators, e.g. (p " + first + " q) " + second
            + " r or p " + first + " (q " + second + " r)", token_.offset);
    }

    // Each Boolean operand contains at most one ungrouped until or release.
    SharedPtrNode temporal_operand(std::size_t nesting) {
        auto left = unary(nesting);
        if (!temporal(token_.kind)) {
            return left;
        }
        const auto op = token_;
        advance();
        auto right = unary(nesting);
        if (temporal(token_.kind)) {
            temporal_chain(op);
        }
        return node(operation<Operator>(op.kind), op.offset, std::move(left), std::move(right));
    }

    SharedPtrNode expression(std::size_t nesting) {
        auto value = temporal_operand(nesting);
        if (precedence(token_.kind) == 0) {
            return value;
        }

        // An explicit stack keeps long right-associative chains off the call stack.
        struct Pending { SharedPtrNode left; Token op; };
        std::vector<Pending> pending;
        const auto reduce = [&] {
            auto& [left, op] = pending.back();
            value = node(operation<Operator>(op.kind), op.offset, std::move(left), std::move(value));
            pending.pop_back();
        };
        while (precedence(token_.kind) != 0) {
            const auto op = token_;
            const int level = precedence(op.kind);
            // Equal precedence reduces on the left, except for implication.
            while (!pending.empty()) {
                const int previous = precedence(pending.back().op.kind);
                if ((previous < level) || ((previous == level) && (op.kind == TokenKind::implication))) {
                    break;
                }
                reduce();
            }
            // Every pending operator will be an ancestor of the next operand.
            if (pending.size() + 1 >= max_formula_depth) {
                fail(DiagnosticCode::depth_limit, "formula AST depth exceeds 256", source_, op.offset);
            }
            pending.push_back({std::move(value), op});
            advance();
            value = temporal_operand(nesting);
        }
        while (!pending.empty()) {
            reduce();
        }
        return value;
    }

    SharedPtrNode atom(Token token) {
        if constexpr (!robust) {
            if (token.text == "true") {
                return node(Operator::truth, token.offset);
            }
            if (token.text == "false") {
                return node(Operator::falsity, token.offset);
            }
        }
        return node(Operator::atom, token.offset, {}, {}, std::string(token.text));
    }

    SharedPtrNode unary(std::size_t nesting) {
        if (nesting >= max_formula_depth) {
            fail(DiagnosticCode::depth_limit, "formula nesting exceeds 256", source_, token_.offset);
        }
        const auto token = token_;
        switch (token.kind) {
        case TokenKind::atom:
            advance();
            return atom(token);
        case TokenKind::negation: case TokenKind::next:
        case TokenKind::eventually: case TokenKind::always: {
            advance();
            auto operand = unary(nesting + 1);
            return node(operation<Operator>(token.kind), token.offset, std::move(operand));
        }
        case TokenKind::left_paren: {
            advance();
            auto result = expression(nesting + 1);
            if (token_.kind != TokenKind::right_paren) {
                syntax("expected ')'", token_.offset);
            }
            advance();
            return result;
        }
        default: syntax("expected an atom, unary operator, or '('", token.offset);
        }
    }

    std::string_view source_;
    const TranslationLimits& limits_;
    std::size_t cursor_ = 0;
    std::size_t nodes_ = 0;
    Token token_{};
};

} // namespace

SharedPtrRltlNode parse(std::string_view source, const TranslationLimits& limits) {
    return Parser<RltlNode>(source, limits).run();
}

SharedPtrAssumptionNode parse_assumption(std::string_view source, const TranslationLimits& limits) {
    return Parser<AssumptionNode>(source, limits).run();
}

} // namespace evrostos::detail
