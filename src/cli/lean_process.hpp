// SPDX-License-Identifier: GPL-3.0-or-later
#pragma once

#include <chrono>
#include <string>
#include <string_view>
#include <sys/types.h>

namespace evrostos::cli {

// One synchronous request at a time. The caller discards this session on any
// failed exchange so unread bytes cannot become another formula's response.
class LeanProcess {
public:
    explicit LeanProcess(const std::string& executable);
    ~LeanProcess();
    LeanProcess(const LeanProcess&) = delete;
    LeanProcess& operator=(const LeanProcess&) = delete;

    void finish() noexcept;
    std::string exchange(std::string_view request, std::chrono::steady_clock::time_point deadline,
                         std::size_t max_bytes);
private:
    pid_t pid_ = -1;
    int socket_ = -1;
};

} // namespace evrostos::cli
