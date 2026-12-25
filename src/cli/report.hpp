// SPDX-License-Identifier: GPL-3.0-or-later
#pragma once

#include "evrostos.hpp"
#include <chrono>
#include <functional>
#include <filesystem>
#include <nlohmann/json.hpp>
#include <vector>

namespace evrostos::cli {

struct BackendArguments;

// Translation roots are stored in this order, from strongest to weakest.
inline constexpr std::array<std::string_view, 4> bit_names{"b1", "b2", "b3", "b4"};

struct ReportInput {
    std::string backend;
    std::filesystem::path model;
    std::string formula;
    std::optional<std::size_t> index = std::nullopt; // One-based position in a batch.
    nlohmann::ordered_json backend_configuration = nullptr; // Stored once for each report.
    std::optional<std::size_t> selected_bit = std::nullopt; // Index into Translation::bits.
    std::string translator = "cpp";
};

struct CommandDiagnostic {
    std::string stage;
    int exit_code;
    int signal;
    bool timed_out;
    bool output_truncated;
    std::string standard_output;
    std::string standard_error;
    std::string diagnostic;
};

// Only attempted checks have an entry. A violated bit carries its validated replay.
struct BitCheck {
    std::string bit;
    backends::CheckOutcome outcome;
    std::string stage;
    std::string message;
    std::optional<CommandDiagnostic> command;
    std::optional<std::string> trace;
};

struct Report {
    std::string json;
    std::string console;
    int exit_code;
    std::optional<std::string> counterexamples;
};

void translator_metadata(nlohmann::ordered_json& fields, const std::string& translator);
Report selected_bit_report(const ReportInput& input, const BitCheck& check,
                           const std::optional<std::string>& ltl_formula);
Report verification_report(const ReportInput& input, const Verification& summary,
                           const std::vector<BitCheck>& checks);
Report error_report(const ReportInput& input, const std::string& message);
Report error_report(const ReportInput& input, const Diagnostic& diagnostic);
// Bind the backend to the batch model and workspace. The caller publishes
// each report before releasing that formula's checker files.
std::function<Report(const ReportInput&)> make_verifier(
    const std::string& backend, const std::filesystem::path& model,
    const std::filesystem::path& workspace, std::chrono::seconds timeout, const BackendArguments& arguments);
Report verify_list(const std::string& backend, const std::filesystem::path& model,
                   const std::filesystem::path& list, const std::filesystem::path& workspace,
                   std::chrono::seconds timeout, const BackendArguments& arguments,
                   std::optional<std::size_t> selected_bit, const std::string& translator);

} // namespace evrostos::cli
