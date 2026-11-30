// SPDX-License-Identifier: GPL-3.0-or-later
#pragma once

#include "serialization.hpp"
#include "evrostos.hpp"

#include <array>
#include <chrono>
#include <filesystem>
#include <limits>
#include <optional>
#include <string>
#include <string_view>
#include <variant>
#include <vector>

namespace evrostos::backends {

enum class SpinStage { validation, version, preprocessing, generation, compilation, search, replay };

struct SpinOptions {
    // Absolute paths. The workspace parent must already exist. Use the pinned
    // evrostos_spin_tool executable and a GCC-compatible C compiler.
    std::filesystem::path executable;
    std::filesystem::path c_compiler;
    std::filesystem::path workspace_parent;
    // One deadline shared by all subprocess stages, including trail replay.
    std::chrono::milliseconds timeout{60000};
    // Verifier transitions, including claim steps; not just Promela statements.
    unsigned int max_depth = 100000;
    // Bounds SPIN's verifier allocator, not compiler or total process memory.
    unsigned int memory_megabytes = 256;
    // Combined stdout/stderr per command; also bounds the trail read for replay.
    std::size_t max_output_bytes = 4 * 1024 * 1024;
    // Original model bytes, before appending the property or expanding includes.
    std::size_t max_model_bytes = 4 * 1024 * 1024;
    SerializationLimits serialization_limits;
    // X is supported by the pinned NXT build and reduction settings used by check().
    // Set false to reject properties containing X during validation.
    bool allow_next = true;
    unsigned int hash_bits = 18; // pan -wN allocates 2^N hash buckets.
    bool verbose_replay = false;
    bool optimize_verifier = false; // Compile the generated C verifier with -O2.
    bool collapse_compression = false;
    // Minimized-automaton storage (-DMA=N). Unset selects the usual state table.
    std::optional<unsigned int> automaton_bytes;
    // The pinned generator documents N < VECTORSZ; this build uses 1024.
    static constexpr unsigned int max_automaton_bytes = 1023;
    static constexpr unsigned int default_automaton_bytes = 100;

    static constexpr unsigned int min_depth = 2;
    // pan parses -m with atoi and prints MEMLIM as a signed integer.
    static constexpr unsigned int max_supported_depth = std::numeric_limits<int>::max();
    static constexpr unsigned int min_hash_bits = 2;
    // pan caps 32-bit builds at 27. On 64-bit builds, 2^N pointers must
    // fit its signed long allocator counters (eight bytes per pointer).
    static constexpr unsigned int max_hash_bits = (sizeof(long) == 4) ? 27 : 59;

    static constexpr unsigned int min_memory_megabytes = 1;
    static constexpr unsigned int max_memory_megabytes = std::numeric_limits<int>::max();

    std::vector<std::string> compile_arguments() const;
    std::vector<std::string> search_arguments() const;
    std::vector<std::string> replay_arguments() const;
};

// Evidence from one command attempt, including partial output after cancellation.
struct SpinCommand {
    SpinStage stage;
    std::vector<std::string> arguments;
    int exit_code = -1; // -1 when no normal exit status was obtained.
    int signal = 0;
    bool timed_out = false;
    bool output_truncated = false;
    std::string standard_output;
    std::string standard_error;
    std::string diagnostic;
};

struct SpinResult {
    CheckOutcome outcome = CheckOutcome::execution_error;
    // Last attempted stage, including the stage that produced an error.
    SpinStage stage = SpinStage::validation;
    std::string message;
    // Each call retains a unique workspace, including failed runs. The caller
    // owns its lifetime. Empty if validation failed before workspace creation.
    std::filesystem::path workspace;
    // Expected trail path after a reported verifier error. Artifact validation
    // can fail if the file is missing or unreadable.
    std::filesystem::path trail;
    // Command attempts in pipeline order, including failed or stopped commands.
    std::vector<SpinCommand> commands;
    // Positive LTL query in the checker's syntax, available after serialization.
    std::optional<std::string> ltl_formula;
};

struct SpinVerification {
    Verification summary;
    // Full evidence for attempted queries in b1..b4 order. Unchecked entries
    // remain empty even when their truth follows from another bit.
    std::array<std::optional<SpinResult>, 4> checks{};
};

using SpinVerificationResult = std::variant<SpinVerification, Diagnostic>;

// Check one positive LTL property over a trusted Promela model. Calls are
// independent and may run concurrently. No shell interpolation of caller paths.
// Subprocess, search, and trail limits return inconclusive; invalid inputs and
// tool failures return execution_error. Allocation failures propagate.
class SpinBackend {
public:
    explicit SpinBackend(SpinOptions options);
    [[nodiscard]] SpinResult check(const std::filesystem::path& model,
                                   const SharedPtrLtlNode& property) const;
    // Translate once and schedule the four bits through the core. Limits in
    // SpinOptions apply per property. The model and includes must stay unchanged
    // throughout the call; each attempted property retains its own workspace.
    [[nodiscard]] SpinVerificationResult verify(
        const std::filesystem::path& model, std::string_view formula,
        const TranslationLimits& limits = {}) const;
private:
    SpinOptions options_;
};

} // namespace evrostos::backends
