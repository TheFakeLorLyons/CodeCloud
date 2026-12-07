// What the backrooms command takes on its command line.
#pragma once

#include <cstdint>
#include <optional>
#include <span>
#include <stdexcept>
#include <string>
#include <string_view>

namespace backrooms {

struct Options {
    std::uint32_t seed = 0;
    int width = 8;
    int height = 5;
    int level = 0;
    std::optional<std::string> moves;
    bool help = false;
};

class UsageError : public std::runtime_error {
public:
    using std::runtime_error::runtime_error;
};

// The options after a command's name; only escape takes --moves.
[[nodiscard]] Options parse_options(std::string_view command, std::span<const char* const> arguments);
[[nodiscard]] std::string usage(std::string_view command);

}  // namespace backrooms
