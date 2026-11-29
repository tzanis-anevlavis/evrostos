// SPDX-License-Identifier: GPL-3.0-or-later
#include "report.hpp"
#include "backend_arguments.hpp"
#ifdef EVROSTOS_NUSMV_EXECUTABLE
#include "backends/nusmv.hpp"
#endif
#ifdef EVROSTOS_SPIN_EXECUTABLE
#include "backends/spin.hpp"
#endif
#include <fstream>
#include <stdexcept>

namespace evrostos::cli {
namespace {

#ifdef EVROSTOS_NUSMV_EXECUTABLE
const char* stage_name(backends::NuSmvStage stage) {
    switch (stage) {
    case backends::NuSmvStage::validation: return "validation";
    case backends::NuSmvStage::version: return "version";
    case backends::NuSmvStage::checking: return "checking";
    }
    throw std::logic_error("unknown NuSMV stage");
}

// Read the BDD-validated trace before the CLI releases the run workspace.
std::string validated_trace(const backends::NuSmvResult& check) {
    std::string trace(std::filesystem::file_size(check.counterexample), '\0');
    std::ifstream input(check.counterexample, std::ios::binary);
    input.exceptions(std::ios::badbit | std::ios::failbit);
    input.read(trace.data(), static_cast<std::streamsize>(trace.size()));
    return trace;
}
#endif

#ifdef EVROSTOS_SPIN_EXECUTABLE
const char* stage_name(backends::SpinStage stage) {
    switch (stage) {
    case backends::SpinStage::validation: return "validation";
    case backends::SpinStage::version: return "version";
    case backends::SpinStage::preprocessing: return "preprocessing";
    case backends::SpinStage::generation: return "generation";
    case backends::SpinStage::compilation: return "compilation";
    case backends::SpinStage::search: return "search";
    case backends::SpinStage::replay: return "replay";
    }
    throw std::logic_error("unknown SPIN stage");
}

std::string validated_trace(const backends::SpinResult& check) {
    // The successful replay contains the readable steps of the validated trail.
    return check.commands.back().standard_output;
}
#endif

template<typename Evidence>
BitCheck bit_check(std::size_t bit, const Evidence& evidence) {
    BitCheck check{.bit = std::string(bit_names.at(bit)), .outcome = evidence.outcome,
                   .stage = stage_name(evidence.stage), .message = evidence.message,
                   .command = std::nullopt, .trace = std::nullopt};
    if (evidence.outcome == backends::CheckOutcome::violated) {
        check.trace = validated_trace(evidence);
    } else if (!evidence.commands.empty() && (evidence.outcome != backends::CheckOutcome::holds)) {
        // Keep the failing tool's explanation after its working files are removed.
        const auto& command = evidence.commands.back();
        check.command = CommandDiagnostic{
            .stage = stage_name(command.stage), .exit_code = command.exit_code, .signal = command.signal,
            .timed_out = command.timed_out, .output_truncated = command.output_truncated,
            .standard_output = command.standard_output, .standard_error = command.standard_error,
            .diagnostic = command.diagnostic};
    }
    return check;
}

// Translate once and submit just the selected root to the backend's LTL checker.
template<typename Checker>
Report verify_selected_bit(const ReportInput& input, Checker check) {
    const auto translation = Evrostos{}.translate(input.formula);
    if (const auto* error = std::get_if<Diagnostic>(&translation)) {
        return error_report(input, *error);
    }
    const auto bit = input.selected_bit.value();
    const auto evidence = check(std::get<Translation>(translation).bits.at(bit));
    return selected_bit_report(input, bit_check(bit, evidence), evidence.ltl_formula);
}

template<typename BackendVerification>
Report make_report(const ReportInput& input, const std::variant<BackendVerification, Diagnostic>& result) {
    if (const auto* error = std::get_if<Diagnostic>(&result)) {
        return error_report(input, *error);
    }
    const auto& verification = std::get<BackendVerification>(result);
    std::vector<BitCheck> checks;
    for (auto remaining = verification.checks.size(); remaining > 0; --remaining) {
        const auto& attempted = verification.checks[remaining - 1];
        if (!attempted.has_value()) {
            continue;
        }
        checks.push_back(bit_check(remaining - 1, *attempted));
    }
    return verification_report(input, verification.summary, checks);
}

} // namespace

std::function<Report(const ReportInput&)> make_verifier(
    const std::string& backend, const std::filesystem::path& model,
    const std::filesystem::path& workspace, std::chrono::seconds timeout, const BackendArguments& arguments) {
#ifdef EVROSTOS_NUSMV_EXECUTABLE
    if (backend == "nusmv") {
        auto options = std::get<backends::NuSmvOptions>(arguments.options);
        options.executable = EVROSTOS_NUSMV_EXECUTABLE;
        options.workspace_parent = workspace;
        options.timeout = timeout;
        return [session = backends::NuSmvModelSession(std::move(options), model)](const ReportInput& input) mutable {
            if (input.selected_bit.has_value()) {
                return verify_selected_bit(input, [&](const SharedPtrLtlNode& property) {
                    return session.check(property);
                });
            }
            return make_report(input, session.verify(input.formula));
        };
    }
#endif
#ifdef EVROSTOS_SPIN_EXECUTABLE
    if (backend == "spin") {
        auto options = std::get<backends::SpinOptions>(arguments.options);
        options.executable = EVROSTOS_SPIN_EXECUTABLE;
        options.c_compiler = EVROSTOS_C_COMPILER;
        options.workspace_parent = workspace;
        options.timeout = timeout;
        return [checker = backends::SpinBackend(std::move(options)), model](const ReportInput& input) {
            if (input.selected_bit.has_value()) {
                return verify_selected_bit(input, [&](const SharedPtrLtlNode& property) {
                    return checker.check(model, property);
                });
            }
            return make_report(input, checker.verify(model, input.formula));
        };
    }
#endif
    return [](const ReportInput& input) {
        return error_report(input, "backend unavailable in this build: " + input.backend);
    };
}

} // namespace evrostos::cli
