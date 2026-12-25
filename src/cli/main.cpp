// SPDX-License-Identifier: GPL-3.0-or-later
#include "output.hpp"
#include "lean_translator.hpp"
#include "backend_arguments.hpp"
#include "backends/detail/process.hpp"
#include <algorithm>
#include <cerrno>
#include <charconv>
#include <cstdlib>
#include <iostream>
#include <limits>
#include <map>
#include <stdexcept>
#include <system_error>
#include <unistd.h>

namespace {
namespace fs = std::filesystem;

constexpr std::string_view usage =
    "Usage: evrostos verify --backend nusmv|spin --model FILE\n"
    "                      (--formula FORMULA | --formula-list FILE.txt|FILE.json)\n"
    "                      [--translator cpp|lean] [--bit b1|b2|b3|b4] [--output FILE] [--timeout-s N] [--max-output-mib N]\n"
    "                      [--backend-args STAGE ARG...]...\n"
    "SPIN: compile -O0|-O2 -DCOLLAPSE -DMA[=N] -DMEMLIM=N, search -mN -wN, replay -v. NuSMV: check -thresh N, -df.\n"
    "Default report: report.json. Validated traces: counterexamples.txt.\n"
    "Default translator: cpp. Lean requires a configured lean_translate executable.\n"
    "Default timeout: 300 seconds per bit.\n";

struct Options {
    std::string backend;
    std::string translator;
    fs::path model;
    std::variant<std::string, fs::path> formulas;
    fs::path output;
    std::chrono::seconds timeout;
    evrostos::cli::BackendArguments arguments;
    std::optional<std::size_t> selected_bit;
};

template<typename Integer>
Integer positive_integer(const std::string& value, std::string_view option, Integer maximum) {
    Integer number = 0;
    const auto end = value.data() + value.size();
    const auto parsed = std::from_chars(value.data(), end, number);
    if ((parsed.ec != std::errc{}) || (parsed.ptr != end) || (number <= 0) || (number > maximum)) {
        throw std::invalid_argument(std::string(option) + " must be an integer between 1 and "
                                    + std::to_string(maximum));
    }
    return number;
}

Options parse_options(int argc, char** argv) {
    if ((argc < 2) || (std::string_view(argv[1]) != "verify")) {
        throw std::invalid_argument("expected the verify command");
    }
    std::map<std::string, std::string> values;
    std::vector<evrostos::cli::ArgumentGroup> groups;
    for (int i = 2; i < argc;) {
        const std::string key(argv[i++]);
        if (key == "--backend-args") {
            if ((i == argc) || std::string_view(argv[i]).starts_with("-")) {
                throw std::invalid_argument("missing stage for --backend-args");
            }
            auto& group = groups.emplace_back(evrostos::cli::ArgumentGroup{argv[i++], {}});
            while ((i < argc) && !std::string_view(argv[i]).starts_with("--")) {
                group.arguments.emplace_back(argv[i++]);
            }
            if (group.arguments.empty()) {
                throw std::invalid_argument("missing arguments for stage " + group.stage);
            }
            continue;
        }
        if ((key != "--translator") && (key != "--backend") && (key != "--model") && (key != "--formula")
            && (key != "--formula-list") && (key != "--bit")
            && (key != "--output") && (key != "--timeout-s") && (key != "--max-output-mib")) {
            throw std::invalid_argument("unknown option: " + key);
        }
        if ((i == argc) || ((key == "--translator") && std::string_view(argv[i]).starts_with("--"))) {
            throw std::invalid_argument("missing value for " + key);
        }
        if (!values.emplace(key, argv[i++]).second) {
            throw std::invalid_argument("duplicate option: " + key);
        }
    }
    for (const auto* key : {"--backend", "--model"}) {
        if (!values.contains(key)) {
            throw std::invalid_argument(std::string("missing required option: ") + key);
        }
    }
    if (values.contains("--formula") == values.contains("--formula-list")) {
        throw std::invalid_argument("supply exactly one of --formula and --formula-list");
    }
    const auto& backend = values.at("--backend");
    auto arguments = evrostos::cli::parse_backend_arguments(backend, std::move(groups));
    const auto max_timeout = evrostos::backends::detail::maximum_timeout(std::chrono::steady_clock::now());
    const auto seconds = values.contains("--timeout-s")
        ? positive_integer(values.at("--timeout-s"), "--timeout-s",
                           std::chrono::duration_cast<std::chrono::seconds>(max_timeout).count()) : 300;
    if (values.contains("--max-output-mib")) {
        constexpr std::size_t bytes_per_mib = 1024 * 1024;
        const auto mib = positive_integer(values.at("--max-output-mib"), "--max-output-mib",
                                          std::numeric_limits<std::size_t>::max() / bytes_per_mib);
        std::visit([mib](auto& options) {
            options.max_output_bytes = mib * bytes_per_mib;
        }, arguments.options);
    }
    std::variant<std::string, fs::path> formulas;
    if (values.contains("--formula-list")) {
        formulas = fs::path(values.at("--formula-list"));
    } else {
        formulas = values.at("--formula");
    }
    std::optional<std::size_t> selected_bit;
    if (values.contains("--bit")) {
        const auto& names = evrostos::cli::bit_names;
        const auto bit = std::find(names.begin(), names.end(), values.at("--bit"));
        if (bit == names.end()) {
            throw std::invalid_argument("--bit must be b1, b2, b3, or b4");
        }
        selected_bit = static_cast<std::size_t>(bit - names.begin());
    }
    const auto translator = values.contains("--translator") ? values.at("--translator") : "cpp";
    if ((translator != "cpp") && (translator != "lean")) {
        throw std::invalid_argument("--translator must be cpp or lean");
    }
    return {backend, translator, values.at("--model"), std::move(formulas),
            values.contains("--output") ? values.at("--output") : "report.json",
            std::chrono::seconds(seconds), std::move(arguments), selected_bit};
}

// Keep generated checker files private. Staging the JSON in the same directory
// tree as the destination lets rename publish a complete report atomically.
class RunDirectory {
public:
    explicit RunDirectory(const fs::path& parent) {
        auto pattern = (parent / ".evrostos-XXXXXX").string();
        if (::mkdtemp(pattern.data()) == nullptr) {
            throw std::system_error(errno, std::generic_category(), "cannot create report workspace");
        }
        path = std::move(pattern);
    }
    RunDirectory(const RunDirectory&) = delete;
    RunDirectory& operator=(const RunDirectory&) = delete;
    ~RunDirectory() {
        std::error_code error;
        fs::remove_all(path, error);
        if (error) {
            std::cerr << "Could not remove " << path << ": " << error.message() << '\n';
        }
    }
    fs::path path;
};

int run(const Options& options) {
    const auto model = fs::absolute(options.model);
    const auto output = fs::absolute(options.output);
    evrostos::cli::validate_output(output, model);
    // Error reports also replace their destination, even if launch fails.
    if (options.translator == "lean") {
        const auto worker = evrostos::cli::lean_executable_path();
        if (!worker.empty()) {
            evrostos::cli::validate_output(output, worker);
        }
    }
    const RunDirectory workspace(output.parent_path());
    evrostos::cli::Report report;
    const auto* list = std::get_if<fs::path>(&options.formulas);
    if (list != nullptr) {
        const auto list_path = fs::absolute(*list);
        evrostos::cli::validate_output(output, list_path);
        report = evrostos::cli::verify_list(options.backend, model, list_path, workspace.path, options.timeout,
                                           options.arguments, options.selected_bit, options.translator);
    } else {
        const evrostos::cli::ReportInput input{options.backend, model, std::get<std::string>(options.formulas),
                                                std::nullopt, options.arguments.metadata(), options.selected_bit,
                                                options.translator};
        try {
            if (!fs::is_regular_file(model)) {
                report = evrostos::cli::error_report(input, "model is not a regular file: " + model.string());
            } else {
                auto verify = evrostos::cli::make_verifier(options.backend, model, workspace.path,
                                                          options.timeout, options.arguments);
                report = verify(input);
            }
        } catch (const std::runtime_error& error) {
            report = evrostos::cli::error_report(input, error.what());
        }
    }
    const auto companion = evrostos::cli::publish_report(report, options.output, workspace.path, model, list);
    std::cout << report.console << '\n';
    if (report.counterexamples.has_value()) {
        std::cout << "Counterexamples: " << companion.string() << '\n';
    }
    std::cout << "Report: " << options.output.string() << '\n';
    return report.exit_code;
}
} // namespace

int main(int argc, char** argv) {
    if (((argc == 2) && (std::string_view(argv[1]) == "--help"))
        || ((argc == 3) && (std::string_view(argv[1]) == "verify")
            && (std::string_view(argv[2]) == "--help"))) {
        std::cout << usage;
        return 0;
    }
    try {
        return run(parse_options(argc, argv));
    } catch (const std::invalid_argument& error) {
        std::cerr << error.what() << '\n' << usage;
    } catch (const std::exception& error) {
        std::cerr << "Error: " << error.what() << '\n';
    }
    return 2;
}
