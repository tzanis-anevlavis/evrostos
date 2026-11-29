// SPDX-License-Identifier: GPL-3.0-or-later
#include "backend_arguments.hpp"
#include <charconv>
#include <limits>
#include <nlohmann/json.hpp>
#include <stdexcept>
#include <utility>

namespace evrostos::cli {
namespace {

// Parse the native operand before constructing argv. Repeated groups may
// repeat a setting, but two different values would make precedence ambiguous.
int integer_operand(std::string_view flag, std::string_view operand, int minimum, int maximum) {
    int value = 0;
    const auto end = operand.data() + operand.size();
    const auto result = std::from_chars(operand.data(), end, value);
    if ((result.ec != std::errc{}) || (result.ptr != end) || (value < minimum) || (value > maximum)) {
        throw std::invalid_argument(std::string(flag) + " requires an integer between "
                                    + std::to_string(minimum) + " and " + std::to_string(maximum));
    }
    return value;
}

void set_once(std::optional<int>& setting, std::string_view flag, int value) {
    if (setting.has_value() && (*setting != value)) {
        throw std::invalid_argument("conflicting values for " + std::string(flag));
    }
    setting = value;
}

backends::SpinOptions spin_options(const std::vector<ArgumentGroup>& groups) {
    backends::SpinOptions options;
    constexpr std::string_view memory_flag = "-DMEMLIM=";
    constexpr std::string_view automaton_flag = "-DMA=";
    std::optional<int> optimization;
    std::optional<int> automaton;
    std::optional<int> memory;
    std::optional<int> depth;
    std::optional<int> hash_bits;
    for (const auto& group : groups) {
        if ((group.stage != "compile") && (group.stage != "search") && (group.stage != "replay")) {
            throw std::invalid_argument("unknown SPIN stage: " + group.stage);
        }
        for (const auto& token : group.arguments) {
            const std::string_view arg(token);
            if ((group.stage == "compile") && arg.starts_with(memory_flag)) {
                set_once(memory, "-DMEMLIM", integer_operand("-DMEMLIM", arg.substr(memory_flag.size()),
                    options.min_memory_megabytes, options.max_memory_megabytes));
            } else if ((group.stage == "compile") && ((arg == "-O0") || (arg == "-O2"))) {
                set_once(optimization, "-O", (arg == "-O2") ? 2 : 0);
            } else if ((group.stage == "compile") && (arg == "-DCOLLAPSE")) {
                options.collapse_compression = true;
            } else if ((group.stage == "compile") && ((arg == "-DMA") || arg.starts_with(automaton_flag))) {
                // The generated verifier interprets -DMA and -DMA=1 as 100 bytes.
                const int value = (arg == "-DMA") ? 1
                    : integer_operand("-DMA", arg.substr(automaton_flag.size()), 1, options.max_automaton_bytes);
                set_once(automaton, "-DMA", (value == 1) ? options.default_automaton_bytes : value);
            } else if ((group.stage == "search") && arg.starts_with("-m")) {
                set_once(depth, "-m", integer_operand("-m", arg.substr(2), options.min_depth, options.max_supported_depth));
            } else if ((group.stage == "search") && arg.starts_with("-w")) {
                set_once(hash_bits, "-w", integer_operand("-w", arg.substr(2), options.min_hash_bits, options.max_hash_bits));
            } else if ((group.stage == "replay") && (arg == "-v")) {
                options.verbose_replay = true;
            } else {
                throw std::invalid_argument("unsupported SPIN " + group.stage + " argument: " + token);
            }
        }
    }
    options.optimize_verifier = (optimization == 2);
    if (automaton.has_value()) {
        options.automaton_bytes = static_cast<unsigned int>(*automaton);
    }
    if (memory.has_value()) {
        options.memory_megabytes = static_cast<unsigned int>(*memory);
    }
    if (depth.has_value()) {
        options.max_depth = static_cast<unsigned int>(*depth);
    }
    if (hash_bits.has_value()) {
        options.hash_bits = static_cast<unsigned int>(*hash_bits);
    }
    return options;
}

backends::NuSmvOptions nusmv_options(const std::vector<ArgumentGroup>& groups) {
    backends::NuSmvOptions options;
    std::optional<int> threshold;
    for (const auto& group : groups) {
        if (group.stage != "check") {
            throw std::invalid_argument("unknown NuSMV stage: " + group.stage);
        }
        for (std::size_t i = 0; i < group.arguments.size(); ++i) {
            if (group.arguments[i] == "-df") {
                options.disable_reachable_states = true;
                continue;
            }
            if (group.arguments[i] != "-thresh") {
                throw std::invalid_argument("unsupported NuSMV check argument: " + group.arguments[i]);
            }
            if (++i == group.arguments.size()) {
                throw std::invalid_argument("missing operand for -thresh");
            }
            set_once(threshold, "-thresh", integer_operand("-thresh", group.arguments[i], 1, std::numeric_limits<int>::max()));
        }
    }
    if (threshold.has_value()) {
        options.partition_threshold = *threshold;
    }
    return options;
}

} // namespace

BackendArguments parse_backend_arguments(std::string_view backend, std::vector<ArgumentGroup> groups) {
    if (backend == "spin") {
        return {spin_options(groups), std::move(groups)};
    }
    if (backend == "nusmv") {
        return {nusmv_options(groups), std::move(groups)};
    }
    throw std::invalid_argument("expected --backend nusmv or spin");
}

nlohmann::ordered_json BackendArguments::metadata() const {
    auto groups = nlohmann::ordered_json::array();
    for (const auto& group : requested) {
        groups.push_back({{"stage", group.stage}, {"arguments", group.arguments}});
    }
    // A stage can be skipped by the bit scheduler. Report the configured argv,
    // using the same builders as the native checker invocations.
    nlohmann::ordered_json effective = nullptr;
    const bool spin = std::holds_alternative<backends::SpinOptions>(options);
#ifdef EVROSTOS_SPIN_EXECUTABLE
    if (spin) {
        const auto& config = std::get<backends::SpinOptions>(options);
        effective = {{"compile", config.compile_arguments()}, {"search", config.search_arguments()},
                     {"replay", config.replay_arguments()}};
    }
#endif
#ifdef EVROSTOS_NUSMV_EXECUTABLE
    if (!spin) {
        effective = {{"check", std::get<backends::NuSmvOptions>(options).check_arguments()}};
    }
#endif
    const auto output_limit = std::visit([](const auto& config) { return config.max_output_bytes; }, options);
    return {{"max_output_bytes", output_limit}, {"pinned_version", spin ? "6.5.2" : "2.7.1"}, {"requested", std::move(groups)},
            {"effective", std::move(effective)}};
}

} // namespace evrostos::cli
