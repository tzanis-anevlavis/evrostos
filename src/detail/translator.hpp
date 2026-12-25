// SPDX-License-Identifier: GPL-3.0-or-later
#pragma once

#include "rltl.hpp"

namespace evrostos::detail {

[[nodiscard]] Translation translate(const SharedPtrRltlNode& formula, std::string_view source,
                                    const TranslationLimits& limits);

// Both the public API and CLI schedule the same four pretranslated roots.
[[nodiscard]] Verification verify_translation(const Translation& translation, const LtlChecker& checker);

} // namespace evrostos::detail
