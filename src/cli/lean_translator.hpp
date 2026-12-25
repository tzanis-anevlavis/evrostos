// SPDX-License-Identifier: GPL-3.0-or-later
#pragma once

#include "evrostos.hpp"
#include "lean_process.hpp"
#include <filesystem>
#include <memory>

namespace evrostos::cli {

inline constexpr unsigned lean_protocol = 1;
inline constexpr char lean_implementation[] = "evrostos-lean/1";

// Resolve the same path for output collision checks and worker launch.
std::filesystem::path lean_executable_path();

// Syntax errors leave the session usable. A failed exchange discards the
// process and its sequence numbers before the next formula.
class LeanTranslator {
public:
    explicit LeanTranslator(std::chrono::seconds timeout) : timeout_(timeout) {}
    ~LeanTranslator();
    TranslationResult translate(std::string_view source, const TranslationLimits& limits = {});

private:
    std::chrono::seconds timeout_;
    std::unique_ptr<LeanProcess> process_;
    std::size_t sequence_ = 0;
};

} // namespace evrostos::cli
