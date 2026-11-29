// SPDX-License-Identifier: GPL-3.0-or-later
#pragma once

#include "backends/nusmv.hpp"
#include "backends/spin.hpp"
#include <nlohmann/json_fwd.hpp>
#include <variant>

namespace evrostos::cli {

// Tokens retain their original boundaries and order for the report.
struct ArgumentGroup {
    std::string stage;
    std::vector<std::string> arguments;
};

struct BackendArguments {
    std::variant<backends::SpinOptions, backends::NuSmvOptions> options;
    std::vector<ArgumentGroup> requested;
    nlohmann::ordered_json metadata() const;
};

BackendArguments parse_backend_arguments(std::string_view backend, std::vector<ArgumentGroup> groups);

} // namespace evrostos::cli
