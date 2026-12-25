// SPDX-License-Identifier: GPL-3.0-or-later
#include "lean_process.hpp"

#include <algorithm>
#include <array>
#include <cerrno>
#include <climits>
#include <fcntl.h>
#include <poll.h>
#include <signal.h>
#include <spawn.h>
#include <stdexcept>
#include <sys/socket.h>
#include <sys/wait.h>
#include <system_error>
#include <thread>
#include <unistd.h>

namespace evrostos::cli {
namespace {

void check(int error) {
    if (error != 0) {
        throw std::system_error(error, std::generic_category(), "Lean translator initialization");
    }
}

// A socket pair allows bounded reads and writes without changing the CLI's
// SIGPIPE disposition. Only the child end becomes standard input and output.
struct Launch {
    int sockets[2]{-1, -1};
    posix_spawn_file_actions_t actions{};
    posix_spawnattr_t attributes{};

    Launch() {
        check(posix_spawn_file_actions_init(&actions));
        const int error = posix_spawnattr_init(&attributes);
        if (error != 0) {
            posix_spawn_file_actions_destroy(&actions);
            check(error);
        }
    }
    ~Launch() {
        posix_spawnattr_destroy(&attributes);
        posix_spawn_file_actions_destroy(&actions);
        for (int fd : sockets) {
            if (fd >= 0) {
                close(fd);
            }
        }
    }
};

using Clock = std::chrono::steady_clock;

void wait_ready(int fd, short event, Clock::time_point deadline) {
    pollfd descriptor{fd, event, 0};
    while (true) {
        const auto remaining = std::chrono::ceil<std::chrono::milliseconds>(deadline - Clock::now());
        if (remaining.count() <= 0) {
            throw std::runtime_error("Lean translation timed out");
        }
        const auto timeout = static_cast<int>(std::min<long long>(remaining.count(), INT_MAX));
        const int ready = poll(&descriptor, 1, timeout);
        if (ready > 0) {
            return;
        }
        if ((ready < 0) && (errno != EINTR)) {
            throw std::system_error(errno, std::generic_category(), "Lean translator poll");
        }
    }
}

} // namespace

LeanProcess::LeanProcess(const std::string& executable) {
    Launch launch;
    if (socketpair(AF_UNIX, SOCK_STREAM, 0, launch.sockets) < 0) {
        check(errno);
    }
    const auto parent = launch.sockets[0];
    const auto child = launch.sockets[1];
    if (fcntl(parent, F_SETFD, FD_CLOEXEC) < 0) {
        check(errno);
    }
#ifdef SO_NOSIGPIPE
    const int enabled = 1;
    if (setsockopt(parent, SOL_SOCKET, SO_NOSIGPIPE, &enabled, sizeof(enabled)) < 0) {
        check(errno);
    }
#endif
    check(posix_spawn_file_actions_addclose(&launch.actions, parent));
    check(posix_spawn_file_actions_adddup2(&launch.actions, child, STDIN_FILENO));
    check(posix_spawn_file_actions_adddup2(&launch.actions, child, STDOUT_FILENO));
    if (child > STDOUT_FILENO) {
        check(posix_spawn_file_actions_addclose(&launch.actions, child));
    }
    check(posix_spawn_file_actions_addopen(&launch.actions, STDERR_FILENO, "/dev/null", O_WRONLY, 0));
    check(posix_spawnattr_setflags(&launch.attributes, POSIX_SPAWN_SETPGROUP));
    check(posix_spawnattr_setpgroup(&launch.attributes, 0));
    char mode[] = "--protocol-v1";
    char* argv[] = {const_cast<char*>(executable.c_str()), mode, nullptr};
    char path[] = "PATH=/usr/bin:/bin";
    char* env[] = {path, nullptr};
    check(posix_spawn(&pid_, executable.c_str(), &launch.actions, &launch.attributes, argv, env));
    socket_ = parent;
    launch.sockets[0] = -1;
}

LeanProcess::~LeanProcess() {
    close(socket_);
    if (pid_ <= 0) {
        return;
    }
    // Abort a failed or unresponsive session, including any descendants.
    kill(-pid_, SIGKILL);
    while ((waitpid(pid_, nullptr, 0) < 0) && (errno == EINTR)) {
    }
}

void LeanProcess::finish() noexcept {
    // EOF ends the Lean loop. Bound the grace period so a peer that ignores
    // EOF cannot delay publication indefinitely.
    shutdown(socket_, SHUT_WR);
    const auto deadline = Clock::now() + std::chrono::milliseconds(50);
    while (Clock::now() < deadline) {
        const auto result = waitpid(pid_, nullptr, WNOHANG);
        if ((result == pid_) || ((result < 0) && (errno == ECHILD))) {
            pid_ = -1;
            return;
        }
        std::this_thread::sleep_for(std::chrono::milliseconds(1));
    }
}

std::string LeanProcess::exchange(std::string_view request, Clock::time_point deadline,
                                  std::size_t max_bytes) {
    int flags = MSG_DONTWAIT;
#ifdef MSG_NOSIGNAL
    flags |= MSG_NOSIGNAL;
#endif
    while (!request.empty()) {
        wait_ready(socket_, POLLOUT, deadline);
        const auto written = send(socket_, request.data(), request.size(), flags);
        if ((written < 0) && ((errno == EINTR) || (errno == EAGAIN))) {
            continue;
        }
        if (written <= 0) {
            throw std::runtime_error("Lean translator terminated during request");
        }
        request.remove_prefix(static_cast<std::size_t>(written));
    }

    std::string response;
    std::array<char, 16384> buffer{};
    while (true) {
        wait_ready(socket_, POLLIN, deadline);
        const auto count = recv(socket_, buffer.data(), buffer.size(), MSG_DONTWAIT);
        if ((count < 0) && ((errno == EINTR) || (errno == EAGAIN))) {
            continue;
        }
        if (count <= 0) {
            throw std::runtime_error("Lean translator terminated with missing or incomplete response "
                                     "(check executable compatibility and resources)");
        }
        response.append(buffer.data(), static_cast<std::size_t>(count));
        if (response.size() > max_bytes) {
            throw std::runtime_error("Lean translation response exceeds byte limit");
        }
        const auto end = response.find('\n', response.size() - static_cast<std::size_t>(count));
        if (end != std::string::npos) {
            if ((end + 1) != response.size()) {
                throw std::runtime_error("unexpected data after Lean response");
            }
            return response;
        }
    }
}

} // namespace evrostos::cli
