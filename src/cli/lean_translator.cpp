// SPDX-License-Identifier: GPL-3.0-or-later
#include "lean_translator.hpp"
#include "detail/ltl_builder.hpp"
#include "detail/parser.hpp"

#include <algorithm>
#include <cstdlib>
#include <cstdint>
#include <map>
#include <nlohmann/json.hpp>
#include <set>
#include <vector>

namespace evrostos::cli {

std::filesystem::path lean_executable_path() {
    const char* configured = std::getenv("EVROSTOS_LEAN_TRANSLATOR");
    return (configured != nullptr) ? configured : EVROSTOS_LEAN_PATH;
}

namespace {

using nlohmann::json;

std::string executable() {
    const auto path = lean_executable_path();
    if (!path.is_absolute() || !std::filesystem::is_regular_file(path)) {
        throw std::runtime_error("Lean translator unavailable: set EVROSTOS_LEAN_TRANSLATOR "
                                 "to the absolute path of lean_translate");
    }
    return path.string();
}

std::string_view symbol(detail::RltlOperator op) {
    switch (op) {
    case detail::RltlOperator::negation: return "!";
    case detail::RltlOperator::conjunction: return "&";
    case detail::RltlOperator::disjunction: return "|";
    case detail::RltlOperator::implication: return "=>";
    case detail::RltlOperator::next: return "rX";
    case detail::RltlOperator::eventually: return "rF";
    case detail::RltlOperator::always: return "rG";
    case detail::RltlOperator::until: return "rU";
    case detail::RltlOperator::release: return "rR";
    case detail::RltlOperator::atom: break;
    }
    throw std::logic_error("expected rLTL operator");
}

struct Source {
    std::set<std::string_view> alphabet;
    std::size_t count = 0;

    json encode(const detail::SharedPtrRltlNode& node) {
        ++count;
        if (node->op == detail::RltlOperator::atom) {
            alphabet.insert(node->atom);
            return node->atom;
        }
        auto tree = json::array({symbol(node->op)});
        tree.push_back(encode(node->left));
        if (node->right != nullptr) {
            tree.push_back(encode(node->right));
        }
        return tree;
    }
};

void require(bool valid, const char* message) {
    if (!valid) {
        throw std::runtime_error(std::string("invalid Lean translation: ") + message);
    }
}

// Reject duplicate keys before the JSON library can overwrite the first value.
// Bound nesting and item count during parsing, before allocating the C++ graph.
json response_graph(const std::string& line, std::size_t sequence, std::size_t max_nodes) {
    require(line.find('\0') == std::string::npos, "literal NUL in response");
    std::vector<std::set<std::string>> keys;
    std::size_t items = 0;
    auto response = json::parse(line, [&](int depth, json::parse_event_t event, const json& value) {
        using Event = json::parse_event_t;
        require((depth <= 4) && (++items <= 8 * max_nodes + 32), "response structure exceeds limit");
        if (event == Event::object_start) {
            keys.emplace_back();
        } else if (event == Event::object_end) {
            keys.pop_back();
        } else if (event == Event::key) {
            require(keys.back().insert(value.get<std::string>()).second, "duplicate JSON key");
        }
        return true;
    });
    require(response.is_array() && (response.size() == 4), "expected protocol envelope");
    require(response[0].is_number_unsigned() && (response[0] == lean_protocol)
            && (response[2] == lean_implementation), "incompatible protocol or implementation");
    require(response[1].is_number_unsigned() && (response[1] == sequence), "wrong request identifier");
    return std::move(response[3]);
}

struct Operation {
    LtlOperator op;
    std::size_t arity;
};

Translation reconstruct(const json& graph, const Source& source, std::string_view formula,
                        std::size_t max_nodes, std::size_t unique_limit) {
    static const std::map<std::string, Operation> operators{
        {"!", {LtlOperator::negation, 1}}, {"X", {LtlOperator::next, 1}},
        {"F", {LtlOperator::eventually, 1}}, {"G", {LtlOperator::always, 1}},
        {"&", {LtlOperator::conjunction, 2}}, {"|", {LtlOperator::disjunction, 2}},
        {"->", {LtlOperator::implication, 2}}, {"U", {LtlOperator::until, 2}},
        {"R", {LtlOperator::release, 2}}};
    require(graph.is_object() && (graph.size() == 3) && (graph.at("ok") == true), "graph header");
    const auto& nodes = graph.at("nodes");
    const auto& roots = graph.at("roots");
    require(nodes.is_array() && (nodes.size() <= max_nodes), "incoming node limit");
    require(roots.is_array() && (roots.size() == 4), "expected four ordered roots");

    // Children must already exist. Counting references also rejects disconnected
    // components because every finite child-first component has a final node.
    detail::LtlBuilder builder(formula, unique_limit);
    std::vector<SharedPtrLtlNode> built;
    std::vector<std::size_t> heights;
    std::vector<bool> referenced(nodes.size());
    const auto index = [&](const json& id) {
        require(id.is_number_unsigned() && (id.get<std::uint64_t>() < built.size()), "invalid DAG index");
        const auto i = id.get<std::size_t>();
        referenced[i] = true;
        return i;
    };
    for (const auto& node : nodes) {
        const auto& op = node.at("op").get_ref<const std::string&>();
        if (op == "atom") {
            const auto& atom = node.at("atom").get_ref<const std::string&>();
            // Every member has already passed the production identifier grammar.
            require((node.size() == 2) && source.alphabet.contains(atom), "invalid or unknown atom");
            built.push_back(builder.make(LtlOperator::atom, 0, {}, {}, atom));
            heights.push_back(1);
            continue;
        }
        const auto found = operators.find(op);
        require(found != operators.end(), "unknown LTL operator");
        const auto [operation, arity] = found->second;
        require(node.size() == (arity + 1), "invalid operator arity");
        const auto left = index(node.at("left"));
        std::size_t height = heights[left];
        SharedPtrLtlNode right;
        if (arity == 2) {
            const auto i = index(node.at("right"));
            right = built[i];
            height = std::max(height, heights[i]);
        }
        // An implication introduces at most four levels above an operand.
        require(height < 4 * detail::max_formula_depth, "graph depth limit");
        heights.push_back(height + 1);
        built.push_back(builder.make(operation, 0, built[left], std::move(right)));
    }
    Translation result;
    for (std::size_t i = 0; i < roots.size(); ++i) {
        result.bits[i] = built[index(roots[i])];
    }
    require(std::find(referenced.begin(), referenced.end(), false) == referenced.end(), "unreachable node");
    return result;
}

} // namespace

LeanTranslator::~LeanTranslator() {
    if (process_ != nullptr) {
        process_->finish();
    }
}

TranslationResult LeanTranslator::translate(std::string_view formula, const TranslationLimits& limits) {
    try {
        const auto ast = detail::parse(formula, limits);
        Source source;
        auto tree = source.encode(ast);
        // Each source constructor contributes at most twelve graph nodes
        // (release). This wire budget precedes structural interning.
        const auto max_nodes = 12 * source.count;
        if (process_ == nullptr) {
            process_ = std::make_unique<LeanProcess>(executable());
            sequence_ = 0;
        }
        auto request = json::array({lean_protocol, ++sequence_});
        request.push_back(std::move(tree));
        const auto line = request.dump() + "\n";
        require(line.size() <= 4 * 1024 * 1024, "request exceeds byte limit");
        const auto deadline = std::chrono::steady_clock::now() + std::min(timeout_, std::chrono::seconds(30));
        // Each compact node fits in 128 bytes excluding the original atom
        // spelling. Bound even a malformed response to a small request.
        const auto bytes = 4096 + 128 * max_nodes + formula.size();
        const auto reply = process_->exchange(line, deadline, std::min<std::size_t>(bytes, 64 * 1024 * 1024));
        const auto graph = response_graph(reply, sequence_, max_nodes);
        return reconstruct(graph, source, formula, max_nodes, limits.max_ltl_nodes);
    } catch (const detail::Failure& error) {
        return error.diagnostic;
    } catch (const json::exception& error) {
        process_.reset();
        throw std::runtime_error("malformed Lean response (JSON error " + std::to_string(error.id) + ")");
    } catch (const std::bad_alloc&) {
        process_.reset();
        throw std::runtime_error("Lean translation exhausted memory");
    } catch (...) {
        process_.reset();
        throw;
    }
}

} // namespace evrostos::cli
